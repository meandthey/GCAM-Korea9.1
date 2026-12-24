# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea adaptation of GCAM 9.1 zgcamusa_L211.resources_fossil.R.
# Legacy output names intentionally retained for the downstream XML module.
# Provisional assumptions: uniform national benchmark price; single Korea
# aggregation subsector per fuel; existing technology/capital parameters.
# Remove the original USA chunk from R/ before enabling this module.

#' module_gcamkorea_L211.resources_fossil
#' Construct fossil resource market, prices, production and technology tables.
#' @param command API command
#' @param ... input data
#' @return Declared input/output names or 27 GCAM level-2 tables.
#' @importFrom assertthat assert_that
#' @importFrom dplyr anti_join filter if_else group_by lag mutate select summarise bind_rows
module_gcamkorea_L211.resources_fossil <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "gcam-usa/A10.fossil_prod_sector",
             FILE = "gcam-usa/gcamkor_A10.fossil_subsector_interp",
             FILE = "gcam-usa/gcamkor_A10.fossil_subsector_logit",
             FILE = "gcam-usa/A10.sector_states",
             FILE = "emissions/A_PrimaryFuelCCoef",
             FILE = "energy/A10.TechChange",
             FILE = "gcam-usa/A10.subsector_interp_states",

             FILE = "gcam-usa/A21.globalrsrctech_coef_USA",
             FILE = "gcam-usa/states_subregions",
             FILE = "gcam-usa/A10.ResSubresourceProdLifetime_USA",
             "L111.ResCurves_EJ_R_Ffos_USA",
             "L111.Prod_EJ_R_F_Yh_USA",
             "L210.RsrcPrice",
             "L210.SubresourcePriceAdder",
             "L210.ResReserveTechLifetime",
             "L210.ResReserveTechDeclinePhase",
             "L210.ResReserveTechProfitShutdown",
             "L210.ResTechShrwt",
             "L211.ReserveCalReserve"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c("L211.PrimaryCO2Coef_USA",
             "L211.Rsrc_F_USA",
             "L211.RsrcPrice_F_USA",
             "L211.RsrcCalProd_USA",
             "L211.RsrcTechChange_USA",
             "L211.RsrcCurves_fos_USA",
             "L211.ResSubresourceProdLifetime_USA",
             "L211.SubresourcePriceAdder_USA",
             "L211.ReserveCalReserve_USA",
             "L211.ResReserveTechLifetime_USA",
             "L211.ResReserveTechDeclinePhase_USA",
             "L211.ResReserveTechProfitShutdown_USA",
             "L211.ResReserveTechInvestmentInput_USA",
             "L211.ResReserveTechShrwt_fossil_USA",
             "L211.Sector_prod_USA",
             "L211.Subsector_prod_USA",
             "L211.SubsShrwtFlt_USA",
             "L211.SubsInterpRule_USA",
             "L211.TechShrwt_USA",
             "L211.TechCoef_USA",
             "L211.TechCal_USA",
             "L211.TFFSubsectorLogit",
             "L211.TFFTechProduction_USA",
             "L211.TFFTechCoef_USA",
             "L211.TFFTechShrwtInterp_USA",
             "L211.ResTechCoef_USA",
             "L211.DeleteRsrc_fos_USA"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Silence package checks
    Geothermal_Hydrothermal_GWh <- State <- available <- b_exp <- cost_modifier <- curve.exponent <- curve_exponent <-
      extractioncost <- generation <- geothermal <- grade <- grade_share <- maxResource <- maxSubResource <- mid.price <-
      mid_p <- mid_price <- object <- offtake <- offtake_share <- region <- renewresource <- smooth.renewable.subresource <-
      state <- unlimited.resource <- value <- year <- year.fillout <- . <-
      sub.renewable.resource <- subresource <- NULL

    # Load required inputs
    A10.fossil_prod_sector <- get_data(all_data, "gcam-usa/A10.fossil_prod_sector", strip_attributes = TRUE)
    A10.fossil_subsector_logit <- get_data(all_data, "gcam-usa/gcamkor_A10.fossil_subsector_logit", strip_attributes = TRUE)
    A10.fossil_subsector_interp <- get_data(all_data, "gcam-usa/gcamkor_A10.fossil_subsector_interp", strip_attributes = TRUE)
    A10.sector_states <- get_data(all_data, "gcam-usa/A10.sector_states", strip_attributes = TRUE)
    A_PrimaryFuelCCoef <- get_data(all_data, "emissions/A_PrimaryFuelCCoef", strip_attributes = TRUE)
    A10.TechChange <- get_data(all_data, "energy/A10.TechChange", strip_attributes = TRUE)
    A10.subsector_interp_states <- get_data(all_data, "gcam-usa/A10.subsector_interp_states", strip_attributes = TRUE)
    A21.globalrsrctech_coef_USA <- get_data(all_data, "gcam-usa/A21.globalrsrctech_coef_USA", strip_attributes = TRUE)
    states_subregions <- get_data(all_data, "gcam-usa/states_subregions", strip_attributes = TRUE)
    L111.ResCurves_EJ_R_Ffos_USA <- get_data(all_data, "L111.ResCurves_EJ_R_Ffos_USA", strip_attributes = TRUE)
    L111.Prod_EJ_R_F_Yh_USA <- get_data(all_data, "L111.Prod_EJ_R_F_Yh_USA", strip_attributes = TRUE)
    L210.RsrcPrice <- get_data(all_data, "L210.RsrcPrice", strip_attributes = TRUE)
    A10.ResSubresourceProdLifetime_USA <- get_data(all_data, "gcam-usa/A10.ResSubresourceProdLifetime_USA", strip_attributes = TRUE)
    L210.SubresourcePriceAdder <- get_data(all_data, "L210.SubresourcePriceAdder", strip_attributes = TRUE)
    L210.ResReserveTechLifetime <- get_data(all_data, "L210.ResReserveTechLifetime", strip_attributes = TRUE)
    L210.ResReserveTechDeclinePhase <- get_data(all_data, "L210.ResReserveTechDeclinePhase", strip_attributes = TRUE)
    L210.ResReserveTechProfitShutdown <- get_data(all_data, "L210.ResReserveTechProfitShutdown", strip_attributes = TRUE)
    L210.ResTechShrwt <- get_data(all_data, "L210.ResTechShrwt", strip_attributes = TRUE)
    L211.ReserveCalReserve <- get_data(all_data, "L211.ReserveCalReserve", strip_attributes = TRUE)

    # ---- Validate Korea configuration and L111 inputs ---------------------
    if (!exists("gcamkorea.KOR_REGION", inherits = TRUE) ||
        !identical(gcamkorea.KOR_REGION, "South Korea")) {
      stop("Set gcamkorea.KOR_REGION <- 'South Korea' in constants.R.", call. = FALSE)
    }
    if (!all(c("state", "grid_region") %in% names(states_subregions))) {
      stop("states_subregions requires state and grid_region columns.", call. = FALSE)
    }
    provinces <- as.character(states_subregions$state)
    stopifnot(length(provinces) == 17L, !anyNA(provinces),
              all(nzchar(provinces)), !anyDuplicated(provinces),
              !anyNA(states_subregions$grid_region),
              length(unique(states_subregions$grid_region)) == 1L,
              !gcamkorea.KOR_REGION %in% provinces)
    for (x in list(L111.Prod_EJ_R_F_Yh_USA, L111.ResCurves_EJ_R_Ffos_USA,
                   L211.ReserveCalReserve)) {
      stopifnot(nrow(x) > 0L, !anyNA(x), all(x$region %in% provinces))
    }
    stopifnot(all(is.finite(L111.Prod_EJ_R_F_Yh_USA$value)),
              all(L111.Prod_EJ_R_F_Yh_USA$value >= 0),
              all(is.finite(L211.ReserveCalReserve$value)),
              all(L211.ReserveCalReserve$value >= 0),
              all(is.finite(L111.ResCurves_EJ_R_Ffos_USA$available)),
              all(L111.ResCurves_EJ_R_Ffos_USA$available >= 0),
              all(is.finite(L111.ResCurves_EJ_R_Ffos_USA$extractioncost)),
              all(L111.ResCurves_EJ_R_Ffos_USA$extractioncost > 0))
    keys <- c("region", "resource", "reserve.subresource")
    stopifnot(!anyDuplicated(L111.Prod_EJ_R_F_Yh_USA[c(keys, "year")]),
              !anyDuplicated(L211.ReserveCalReserve[c(keys, "year")]),
              !anyDuplicated(L111.ResCurves_EJ_R_Ffos_USA[c(keys, "grade")]))
    p_keys <- distinct(L111.Prod_EJ_R_F_Yh_USA, region, resource, reserve.subresource)
    c_keys <- distinct(L111.ResCurves_EJ_R_Ffos_USA, region, resource, reserve.subresource)
    stopifnot(nrow(anti_join(p_keys, c_keys, by = keys)) == 0L,
              nrow(anti_join(c_keys, p_keys, by = keys)) == 0L)

    # Validate both single national production subsector input tables.
    expected <- c("coal production", "crude oil production", "natural gas production")
    for (x in list(A10.fossil_subsector_interp, A10.fossil_subsector_logit)) {
      stopifnot(nrow(x) == 3L, setequal(x$supplysector, expected),
                all(x$subsector == paste("Korea", x$supplysector)))
    }

    # ===================================================
    # Perform computations

    # Part 1: construct XML structures for state-level resources
    # -------------------------------------------------------------------------------------------

    # Structure for "natural gas production", "crude oil production", and "coal production" supply sectors
    A10.fossil_prod_sector %>%
      mutate(region = gcamkorea.KOR_REGION,
             logit.year.fillout = min(MODEL_BASE_YEARS)) %>%
      select(LEVEL2_DATA_NAMES[["Supplysector"]],logit.type) -> L211.Supplysector_FFprod

    # L211.Rsrc_F_USA: fossil resource parameters
    L111.Prod_EJ_R_F_Yh_USA %>%
      select(region, resource) %>%
      distinct() %>%
      mutate(output.unit = "EJ",
             price.unit = "1975$/GJ",
             market = region) -> L211.Rsrc_F_USA

    # L211.RsrcPrice_F_USA: use Global GCAM's Korea benchmark price
    # for every producing province (price scalar = 1).
    # These are not measured Korean provincial wellhead/mine prices.
    KOR_resource_prices <- L210.RsrcPrice %>%
      filter(region == gcamkorea.KOR_REGION,
             year %in% MODEL_BASE_YEARS,
             resource %in% c("coal", "crude oil", "natural gas")) %>%
      select(year, resource, price)
    stopifnot(!anyDuplicated(KOR_resource_prices[c("resource", "year")]),
              !anyNA(KOR_resource_prices),
              all(is.finite(KOR_resource_prices$price)),
              all(KOR_resource_prices$price > 0))

    L111.Prod_EJ_R_F_Yh_USA %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      select(region, resource, year) %>%
      distinct() %>%
      left_join_error_no_match(KOR_resource_prices,
                               by = c("resource", "year")) -> L211.RsrcPrice_F_USA

    # L211.RsrcTechChange_USA: resource technological change
    L111.Prod_EJ_R_F_Yh_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      # YZ add lines so that we can left_join by both resource and subresource
      mutate(type = case_when(
        resource == "natural gas" ~ "natural gas",
        resource == "coal" ~ "coal",
        reserve.subresource == "onshore conventional oil" ~ "crude oil",
        grepl("offshore oil",reserve.subresource) ~ "crude oil",
        reserve.subresource == "onshore unconventional oil" ~ "crude oil",
        reserve.subresource == "onshore unconventional heavy oil" ~ "unconventional oil")
      ) %>%
      # use core GCAM tech.change assumptions
      # use left_join becuase we need to copy this to different years (so number of rows will change)
      left_join(A10.TechChange %>% tidyr::gather(year, techChange, -resource, -subresource),
                by = c("resource","type"="subresource"),
                relationship = "many-to-many") %>%
      mutate(year.fillout = as.integer(year)) %>%
      select(region, resource, reserve.subresource, year.fillout, techChange) ->
      L211.RsrcTechChange_USA

    # L211.RsrcCurves_fos_USA: resource grades and extraction costs
    # this one has been created in level 1 data
    L211.RsrcCurves_fos_USA <- L111.ResCurves_EJ_R_Ffos_USA

    # L211.DepresourceCal: subresource calproduction
    L111.Prod_EJ_R_F_Yh_USA %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      rename(cal.production = value) %>%
      select(region, resource, reserve.subresource, year, cal.production) -> L211.RsrcCalProd_USA

    # Part 2: Create state regional fossil fuel sectors which aggregate resource types.
    # -------------------------------------------------------------------------------------------
    # 1) reserve.subresource lifetime - follow national assumption
    L211.RsrcCalProd_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      left_join_error_no_match(A10.ResSubresourceProdLifetime_USA,
                               by = c("resource","reserve.subresource")) -> L211.ResSubresourceProdLifetime_USA

    # 2) reserve.subresource price adder in 2100 - follow national assumption
    L211.RsrcCalProd_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      # create a mapping type to match core GCAM's fossil fuel category
      mutate(type = case_when(
        resource == "natural gas" ~ "natural gas",
        resource == "coal" ~ "coal",
        reserve.subresource %in% c("onshore conventional oil","offshore oil","onshore unconventional oil") ~ "crude oil",
        reserve.subresource == "onshore unconventional heavy oil" ~ "unconventional oil")
      ) %>%
      # YZ 6/18/2025 use left_join because there will be NAs for crude oil, because the price adder is no longer there for
      # crude oil subresources (crude oil and unconv oil) due to C++ update which is committed as a part of the BYU21.
      # The previous values used for price adders were effectively workarounds for a bug or undefined behavior in how adders
      # were calibrated in regions with zero historical production (a common case for unconventional oil). The C++ code
      # was updated to calibrate price adders more appropriately in these scenarios, ensuring unconventional oil is only
      # produced once conventional resources are exhausted (excluding future tech change and natural gas effects).
      left_join(L210.SubresourcePriceAdder %>%
                                 filter(region == gcamkorea.KOR_REGION) %>%
                                 select(resource, subresource, year, price.adder),
                               by = c("resource", "type" = "subresource"),
                               relationship = "many-to-many") %>%
      na.omit() %>%
      select(-type) -> L211.SubresourcePriceAdder_USA

    # 3) historical calculated reserve
    L211.ReserveCalReserve %>%
      rename(cal.reserve = value) %>%
      select(region, resource, reserve.subresource, year, cal.reserve) ->
      L211.ReserveCalReserve_USA

    # Keep L111-calculated reserves. If a future-only speculative or heavy
    # oil category lacks a calibration record, add a zero only when historical
    # production is zero (avoids duplicate or conflicting calibration keys).
    L211.RsrcCalProd_USA %>%
      filter(grepl('(speculative|unconventional heavy)', reserve.subresource),
             cal.production == 0) %>%
      select(region, resource, reserve.subresource, year,
             cal.reserve = cal.production) %>%
      anti_join(L211.ReserveCalReserve_USA,
                by = c("region", "resource", "reserve.subresource", "year")) %>%
      bind_rows(L211.ReserveCalReserve_USA, .) -> L211.ReserveCalReserve_USA

    # some error checking to ensure we didn't accidentally strand some reserve by assumption
    L211.ReserveCalReserve_USA %>%
      anti_join(L211.ResSubresourceProdLifetime_USA, by=c("region", "resource", "reserve.subresource")) %>%
      filter(cal.reserve > 0) ->
      L211.ReserveCalReserve_USA.check
    assert_that(nrow(L211.ReserveCalReserve_USA.check) == 0)

    # drop rows for region + resource + reserve.subresource which we assume to never exist
    # note the error checking above to ensure we do not drop any which actually produced
    # historically
    L211.ReserveCalReserve_USA %>%
      inner_join(L211.ResSubresourceProdLifetime_USA, by=c("region", "resource", "reserve.subresource")) %>%
      select(-avg.prod.lifetime) %>%
      distinct()->
      L211.ReserveCalReserve_USA

    # 4) reserve.subresource technology lifetime - follow national assumption
    L211.RsrcCalProd_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      # create a mapping type to match core GCAM's fossil fuel category
      mutate(type = case_when(
        resource == "natural gas" ~ "natural gas",
        resource == "coal" ~ "coal",
        reserve.subresource %in% c("onshore conventional oil","offshore oil","onshore unconventional oil") ~ "crude oil",
        reserve.subresource == "onshore unconventional heavy oil" ~ "unconventional oil")
      ) %>%
      # use left_join because number of rows will be changes (copy to all years)
      left_join(L210.ResReserveTechLifetime %>%
                  filter(region == gcamkorea.KOR_REGION) %>%
                  select(resource, reserve.subresource, year, lifetime),
                by = c("resource", "type" = "reserve.subresource"),
                relationship = "many-to-many") %>%
      mutate(resource.reserve.technology = reserve.subresource) %>%
      select(names(L210.ResReserveTechLifetime)) -> L211.ResReserveTechLifetime_USA

    # 5) reserve.resource.technology decline.phase.percent - follow national assumption
    L211.RsrcCalProd_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      # create a mapping type to match core GCAM's fossil fuel category
      mutate(type = case_when(
        resource == "natural gas" ~ "natural gas",
        resource == "coal" ~ "coal",
        reserve.subresource %in% c("onshore conventional oil","offshore oil","onshore unconventional oil") ~ "crude oil",
        reserve.subresource == "onshore unconventional heavy oil" ~ "unconventional oil")
      ) %>%
      left_join(L210.ResReserveTechDeclinePhase %>%
                  filter(region == gcamkorea.KOR_REGION) %>%
                  select(resource, reserve.subresource, year, decline.phase.percent),
                by = c("resource", "type" = "reserve.subresource"),
                relationship = "many-to-many") %>%
      mutate(resource.reserve.technology = reserve.subresource) %>%
      select(names(L210.ResReserveTechDeclinePhase)) -> L211.ResReserveTechDeclinePhase_USA

    # 6) reserve.resource.technology profit.shutdown parameters - follow national assumption
    L211.RsrcCalProd_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      # create a mapping type to match core GCAM's fossil fuel category
      mutate(type = case_when(
        resource == "natural gas" ~ "natural gas",
        resource == "coal" ~ "coal",
        reserve.subresource %in% c("onshore conventional oil","offshore oil","onshore unconventional oil") ~ "crude oil",
        reserve.subresource == "onshore unconventional heavy oil" ~ "unconventional oil")
      ) %>%
      left_join(L210.ResReserveTechProfitShutdown %>%
                  filter(region == gcamkorea.KOR_REGION) %>%
                  select(resource, reserve.subresource, year, median.shutdown.point, profit.shutdown.steepness),
                by = c("resource", "type" = "reserve.subresource"),
                relationship = "many-to-many") %>%
      mutate(resource.reserve.technology = reserve.subresource) %>%
      select(names(L210.ResReserveTechProfitShutdown)) -> L211.ResReserveTechProfitShutdown_USA

    # investment inputs for tracking capital
    L211.ResSubresourceProdLifetime_USA %>%
      mutate(resource.reserve.technology = reserve.subresource,
             capital.ratio = socioeconomics.RESOURCE_CAPITAL_RATIO,
             interest.rate = socioeconomics.DEFAULT_INTEREST_RATE,
             payback.years = round(avg.prod.lifetime / 2),
             invest.unit.conversion = 1,
             minicam.non.energy.input = "resource-investment",
             tracking.market = socioeconomics.EN_CAPITAL_MARKET_NAME) %>%
      repeat_add_columns(tibble(year = MODEL_YEARS)) %>%
      select(LEVEL2_DATA_NAMES[["ResReserveTechInvestmentInput"]]) ->
      L211.ResReserveTechInvestmentInput_USA

    # 7) reserve.resource.technology share.weight - follow national assumption
    L211.RsrcCalProd_USA %>%
      select(region, resource, reserve.subresource) %>%
      distinct() %>%
      # create a mapping type to match core GCAM's fossil fuel category
      mutate(type = case_when(
        resource == "natural gas" ~ "natural gas",
        resource == "coal" ~ "coal",
        reserve.subresource %in% c("onshore conventional oil","offshore oil","onshore unconventional oil") ~ "crude oil",
        reserve.subresource == "onshore unconventional heavy oil" ~ "unconventional oil")
      ) %>%
      left_join(L210.ResTechShrwt %>%
                  filter(region == gcamkorea.KOR_REGION) %>%
                  select(resource, subresource, year, share.weight),
                by = c("resource", "type" = "subresource"),
                relationship = "many-to-many") %>%
      mutate(resource.reserve.technology = reserve.subresource) %>%
      select(region, resource, reserve.subresource, resource.reserve.technology, year, share.weight) -> L211.ResReserveTechShrwt_fossil_USA

    # Part 3: Create state regional natural gas sectors which aggregate resource types.
    # -------------------------------------------------------------------------------------------

    # L211.Sector: Regional natural gas sector to aggregate gas types.
    L111.Prod_EJ_R_F_Yh_USA %>%
      distinct(region, resource) -> L211.Rsrc_F_regions

    # logit assumptions
    L211.Rsrc_F_regions %>%
      mutate(supplysector = paste0(resource, " production"),
             logit.year.fillout = min(MODEL_BASE_YEARS)) %>%
      left_join_error_no_match(A10.sector_states,
                               by = 'supplysector',ignore_columns = 'logit.type')-> L211.Sector

    L211.Supplysector_FFprod %>%
      bind_rows(L211.Sector) %>%
      select(LEVEL2_DATA_NAMES[["Supplysector"]],logit.type) -> L211.Sector_prod_USA

    # Add national and province fossil production sectors to CO2 coefficients
    L211.Sector_prod_USA %>%
      select(region, supplysector) %>%
      distinct() %>%
      mutate(PrimaryFuelCO2Coef.name = gsub(" production", "", supplysector)) %>%
      left_join_error_no_match(A_PrimaryFuelCCoef, by = "PrimaryFuelCO2Coef.name") %>%
      select(region, PrimaryFuelCO2Coef.name, PrimaryFuelCO2Coef) -> L211.PrimaryCO2Coef_USA

    # L211.Subsector_prod_USA: state natural gas subsector to aggregate gas types
    L111.Prod_EJ_R_F_Yh_USA %>%
      select(region, subsector = resource) %>%
      distinct(region, subsector) %>%
      mutate(supplysector = paste0(subsector, " production"),
             logit.year.fillout = min(MODEL_BASE_YEARS)) %>%
      left_join_error_no_match(A10.sector_states, by = 'supplysector', ignore_columns = 'logit.type') %>%
      select(region, supplysector, subsector, logit.year.fillout, logit.exponent, logit.type) -> L211.Subsector_prod_USA

    # L211.SubsInterpRule: state natural gas subsector interpolation rules
    # Shareweight defaults to zero, which will get reset by tech cal if appropriate
    L211.Subsector_prod_USA %>%
      mutate(year.fillout = min(MODEL_BASE_YEARS),
             share.weight = 0) %>%
      select(LEVEL2_DATA_NAMES[["SubsectorShrwtFllt"]]) -> L211.SubsShrwtFlt_USA

    # Warning: we should partition this table in two if to.value is not NA
    L211.Subsector_prod_USA %>%
      select(LEVEL2_DATA_NAMES[["Subsector"]]) %>%
      left_join(A10.subsector_interp_states, by = c("supplysector", "subsector")) %>%
      set_years() %>%
      mutate(from.year = as.character(from.year),
             to.year = as.character(to.year)) %>%
      select(LEVEL2_DATA_NAMES[["SubsectorInterp"]]) -> L211.SubsInterpRule_States

    # L211.TechInput: Pass through tech
    L211.Subsector_prod_USA %>%
      distinct(region, supplysector,subsector) %>%
      mutate(technology = subsector) %>%
      repeat_add_columns(tibble("year" = MODEL_YEARS)) -> L211.TechInput

    L211.TechInput %>%
      mutate(share.weight = if_else(year <= MODEL_FINAL_BASE_YEAR, 0, 1)) %>%
      select(LEVEL2_DATA_NAMES[["TechShrwt"]]) -> L211.TechShrwt

    L211.TechInput %>%
      mutate(minicam.energy.input = technology,
             coefficient = 1,
             market.name = region) %>%
      select(LEVEL2_DATA_NAMES[["TechCoef"]]) -> L211.TechCoef

    # L211.TechCal_USA: natural gas resource calibration
    L111.Prod_EJ_R_F_Yh_USA %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      filter(value > 0) %>%
      group_by(region, resource, year) %>%
      summarise(value = sum(value)) %>%
      ungroup() %>%
      mutate(supplysector = paste0(resource, " production"),
             subsector = resource,
             stub.technology = resource,
             minicam.energy.input = resource,
             calibrated.value = round(value, 7),
             share.weight.year = year,
             subs.share.weight = 1,
             tech.share.weight = 1) %>%
      select(LEVEL2_DATA_NAMES[["StubTechCalInput"]]) -> L211.TechCal_USA

    # Part 4: Add these resources to the traded natural gas sector
    # -------------------------------------------------------------------------------------------
    L111.Prod_EJ_R_F_Yh_USA %>%
      group_by(region, resource, year) %>%
      summarise(value = sum(value)) %>%
      ungroup() -> L211.fossil_prod_state_Yh_EJ

    A10.fossil_subsector_interp %>%
      mutate(region = gcamkorea.KOR_REGION) -> L211.TFFSubsInterp_USA

    # "L211.TFFSubsInterp: The interpolation rule for the regions in the traded natural gas sector."
    L211.SubsInterpRule_States %>%
      bind_rows(L211.TFFSubsInterp_USA) %>%
      set_years()-> L211.SubsInterpRule_USA

    # L211.TFFSubsectorLogit: The subsector logits for the regions in the traded natural gas sector.
    A10.fossil_subsector_logit %>%
      mutate(region = gcamkorea.KOR_REGION,
             logit.year.fillout = min(MODEL_BASE_YEARS))-> L211.TFFSubsectorLogit

    # "L211.TFFTech: create the tech to simply pass through state production"
    L211.fossil_prod_state_Yh_EJ %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      mutate(market.name = region,
             minicam.energy.input = paste0(resource, " production"),
             region = gcamkorea.KOR_REGION,
             supplysector = minicam.energy.input,
             subsector = paste("Korea", supplysector),
             technology = paste(market.name, supplysector)) -> L211.TFFTech

    L211.TFFTech %>%
      mutate(calOutputValue = round(value, energy.DIGITS_CALOUTPUT),
             share.weight.year = year,
             subs.share.weight = if_else(value > 0, 1, 0 ),
             tech.share.weight = subs.share.weight) %>%
      select(LEVEL2_DATA_NAMES[["Production"]]) -> L211.TFFTechProduction

    # use production share as the share.weight for subsector and technology
    # One Korea subsector per fuel; technology share splits province production.
    # YZ 2024.03.05 do not need to use production shares as the shareweights,
    # because GCAM automatically calibrates historical shareweights.
    L211.TFFTechProduction_subsector_share <- L211.TFFTechProduction %>%
      group_by(region, supplysector, subsector, year) %>%
      dplyr::summarise(subsector.sum = sum(calOutputValue)) %>%
      ungroup() %>%
      group_by(region, supplysector, year) %>%
      mutate(subsector.share = subsector.sum / sum(subsector.sum)) %>%
      ungroup() %>%
      replace_na(list(subsector.share = 0)) %>%
      select(region, supplysector, subsector, year, subsector.share)

    L211.TFFTechProduction_tech_share <- L211.TFFTechProduction %>%
      group_by(region, supplysector, subsector, year) %>%
      mutate(tech.share = calOutputValue / sum(calOutputValue)) %>%
      ungroup() %>%
      replace_na(list(tech.share = 0)) %>%
      select(region, supplysector, subsector, technology, year, tech.share)

    # update share-weight
    L211.TFFTechProduction_USA <- L211.TFFTechProduction %>%
      left_join_error_no_match(L211.TFFTechProduction_subsector_share,
                               by = c("region", "supplysector", "subsector", "year")) %>%
      left_join_error_no_match(L211.TFFTechProduction_tech_share,
                               by = c("region", "supplysector", "subsector", "technology", "year")) %>%
      mutate(subs.share.weight = if_else(subsector.share==0,0,1),
             tech.share.weight = if_else(tech.share==0,0,1)) %>%
      select(LEVEL2_DATA_NAMES[["Production"]])

    L211.TFFTech %>%
      mutate(coefficient = 1) %>%
      select(LEVEL2_DATA_NAMES[["TechCoef"]]) %>%
      select(-year) %>%
      distinct() %>%
      repeat_add_columns(tibble("year" = MODEL_YEARS)) %>%
      select(LEVEL2_DATA_NAMES[["TechCoef"]]) -> L211.TFFTechCoef

    # fix share-weight as the calibrated base-year value
    L211.TFFTechProduction_USA %>%
      mutate(apply.to = 'share-weight',
             from.year = MODEL_FINAL_BASE_YEAR,
             to.year = max(MODEL_FUTURE_YEARS),
             interpolation.function = 'fixed') %>%
      select(LEVEL2_DATA_NAMES[["TechInterp"]]) %>%
      distinct()->L211.TFFTechShrwtInterp

    # Part 5: unconventional heavy oil technology coefficients.
    # Current Korea L111 has no such resource; return a typed zero-row table
    # rather than accidentally generating NA province rows via full_join.
    unconv_heavy_oil_provinces <- L111.ResCurves_EJ_R_Ffos_USA %>%
      filter(reserve.subresource == "onshore unconventional heavy oil") %>%
      pull(region) %>% unique()

    if (!length(unconv_heavy_oil_provinces)) {
      L211.ResTechCoef_USA <- tibble(
        region = character(), resource = character(),
        reserve.subresource = character(), resource.reserve.technology = character(),
        year = integer(), minicam.energy.input = character(),
        coefficient = numeric(), market.name = character()) %>%
        select(LEVEL2_DATA_NAMES[["ResReserveTechCoefMkt"]])
    } else {
      A21.globalrsrctech_coef_USA %>%
        gather_years(value_col = "coefficient") %>%
        complete(nesting(resource, reserve.subresource, resource.reserve.technology,
                         minicam.energy.input),
                 year = c(year, HISTORICAL_YEARS, MODEL_FUTURE_YEARS)) %>%
        arrange(resource, year) %>%
        group_by(resource, reserve.subresource, resource.reserve.technology,
                 minicam.energy.input) %>%
        mutate(coefficient = approx_fun(year, coefficient, rule = 1)) %>%
        ungroup() %>%
        filter(year %in% MODEL_YEARS) %>%
        repeat_add_columns(tibble(region = unconv_heavy_oil_provinces)) %>%
        left_join_error_no_match(select(states_subregions, state, grid_region),
                                 by = c("region" = "state")) %>%
        mutate(market.name = if_else(minicam.energy.input %in% gcamusa.REGIONAL_FUEL_MARKETS,
                                     grid_region, region)) %>%
        select(LEVEL2_DATA_NAMES[["ResReserveTechCoefMkt"]]) -> L211.ResTechCoef_USA
    }

    # Delete existing South Korea fossil subresources
    L211.DeleteRsrc_fos_USA <- tibble(region = gcamkorea.KOR_REGION, resource = unique(L211.Rsrc_F_USA$resource))

    # ===================================================
    # ---- Output aliases and validation ------------------------------------
    L211.TechShrwt_USA <- L211.TechShrwt
    L211.TechCoef_USA <- L211.TechCoef
    L211.TFFTechCoef_USA <- L211.TFFTechCoef
    L211.TFFTechShrwtInterp_USA <- L211.TFFTechShrwtInterp

    # NA logit.type is an intentional default in original A10.sector_states.
    # All other output fields should be populated (oil price adders are omitted).
    output_names <- c(
      "L211.PrimaryCO2Coef_USA", "L211.Rsrc_F_USA", "L211.RsrcPrice_F_USA",
      "L211.RsrcCalProd_USA", "L211.RsrcTechChange_USA", "L211.RsrcCurves_fos_USA",
      "L211.ResSubresourceProdLifetime_USA", "L211.SubresourcePriceAdder_USA",
      "L211.ReserveCalReserve_USA", "L211.ResReserveTechLifetime_USA",
      "L211.ResReserveTechDeclinePhase_USA", "L211.ResReserveTechProfitShutdown_USA",
      "L211.ResReserveTechInvestmentInput_USA", "L211.ResReserveTechShrwt_fossil_USA",
      "L211.Sector_prod_USA", "L211.Subsector_prod_USA", "L211.SubsShrwtFlt_USA",
      "L211.SubsInterpRule_USA", "L211.TechShrwt_USA", "L211.TechCoef_USA",
      "L211.TechCal_USA", "L211.TFFSubsectorLogit", "L211.TFFTechProduction_USA",
      "L211.TFFTechCoef_USA", "L211.TFFTechShrwtInterp_USA", "L211.ResTechCoef_USA",
      "L211.DeleteRsrc_fos_USA")
    optional_empty <- c("L211.ResTechCoef_USA", "L211.SubresourcePriceAdder_USA",
                        "L211.TechCal_USA")
    for (nm in output_names) {
      x <- get(nm)
      stopifnot(tibble::is_tibble(x), !anyDuplicated(x),
                all(x$region %in% c(provinces, gcamkorea.KOR_REGION)))
      if (!nm %in% optional_empty && nrow(x) == 0L) {
        stop("Unexpected empty output: ", nm, call. = FALSE)
      }
      check_cols <- setdiff(names(x), "logit.type")
      if (anyNA(x[check_cols])) stop("Unexpected NA in ", nm, call. = FALSE)
      if (any(vapply(x[vapply(x, is.numeric, logical(1))], function(y)
        any(!is.finite(y)), logical(1)))) {
        stop("Non-finite numeric output: ", nm, call. = FALSE)
      }
    }
    stopifnot(!anyDuplicated(L211.ReserveCalReserve_USA[c(keys, "year")]))
    # National pass-through production must match the L111 calibration sums.
    expected_cal <- L111.Prod_EJ_R_F_Yh_USA %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      group_by(region, resource, year) %>%
      summarise(expected = sum(value), .groups = "drop")
    actual_cal <- L211.TFFTechProduction_USA %>%
      mutate(resource = sub(" production$", "", supplysector),
             region = sub(" (coal|crude oil|natural gas) production$", "", technology)) %>%
      select(region, resource, year, actual = calOutputValue)
    cal_check <- full_join(expected_cal, actual_cal,
                           by = c("region", "resource", "year"))
    stopifnot(!anyNA(cal_check),
              all(abs(cal_check$actual - cal_check$expected) <=
                    0.5 * 10^(-energy.DIGITS_CALOUTPUT) + 1e-9))
    message("KOR L211: 27 output tables created; national pass-through production checked.")

    # ---- Output metadata (direct declared precursors) ----------------------
    tag <- function(x, title, units, comment, precursors) {
      x %>% add_title(title) %>% add_units(units) %>% add_comments(comment) %>%
        add_precursors(precursors)
    }
    P <- "L111.Prod_EJ_R_F_Yh_USA"
    C <- "L111.ResCurves_EJ_R_Ffos_USA"
    S <- "gcam-usa/A10.sector_states"
    F <- "gcam-usa/A10.fossil_prod_sector"
    I <- "gcam-usa/gcamkor_A10.fossil_subsector_interp"
    G <- "gcam-usa/gcamkor_A10.fossil_subsector_logit"
    L <- "gcam-usa/A10.ResSubresourceProdLifetime_USA"
    M <- "gcam-usa/states_subregions"

    L211.PrimaryCO2Coef_USA <- tag(L211.PrimaryCO2Coef_USA, "Korea fossil CO2 coefficients", "kg C/GJ",
       "National and province primary fossil carbon coefficients", c(P, F, S, "emissions/A_PrimaryFuelCCoef"))
    L211.Rsrc_F_USA <- tag(L211.Rsrc_F_USA, "Korea province fossil resource parameters", "EJ; 1975$/GJ",
       "Province resource markets", c(P, M))
    L211.RsrcPrice_F_USA <- tag(L211.RsrcPrice_F_USA, "Korea province fossil benchmark prices", "1975$/GJ",
       "Global GCAM Korea benchmark used unchanged for all provinces", c(P, "L210.RsrcPrice"))
    L211.RsrcCalProd_USA <- tag(L211.RsrcCalProd_USA, "Korea fossil resource calibrated production", "EJ",
       "L111 production in model calibration years", P)
    L211.RsrcTechChange_USA <- tag(L211.RsrcTechChange_USA, "Korea resource technological change", "unitless",
       "Core GCAM technological change by mapped resource type", c(P, "energy/A10.TechChange"))
    L211.RsrcCurves_fos_USA <- tag(L211.RsrcCurves_fos_USA, "Korea province fossil supply curves", "EJ; 1975$/GJ",
       "Provisional L111 resource curves, unchanged", C)
    L211.ResSubresourceProdLifetime_USA <- tag(L211.ResSubresourceProdLifetime_USA, "Korea reserve production lifetime", "years",
       "Retain L111 subresource production lifetime assumption", c(P, L))
    L211.SubresourcePriceAdder_USA <- tag(L211.SubresourcePriceAdder_USA, "Korea subresource price adder", "1975$/GJ",
       "Core national assumptions; oil omitted where not defined", c(P, "L210.SubresourcePriceAdder"))
    L211.ReserveCalReserve_USA <- tag(L211.ReserveCalReserve_USA, "Korea historical reserve additions", "EJ",
       "Preserve L111 back-calculated historical reserves", c(P, L, "L211.ReserveCalReserve"))
    L211.ResReserveTechLifetime_USA <- tag(L211.ResReserveTechLifetime_USA, "Korea reserve technology lifetime", "years",
       "Copy Global GCAM Korea technology lifetime", c(P, "L210.ResReserveTechLifetime"))
    L211.ResReserveTechDeclinePhase_USA <- tag(L211.ResReserveTechDeclinePhase_USA, "Korea reserve technology decline phase", "fraction",
       "Copy national decline phase", c(P, "L210.ResReserveTechDeclinePhase"))
    L211.ResReserveTechProfitShutdown_USA <- tag(L211.ResReserveTechProfitShutdown_USA, "Korea reserve technology shutdown parameters", "unitless",
       "Copy national profit shutdown parameters", c(P, "L210.ResReserveTechProfitShutdown"))
    L211.ResReserveTechInvestmentInput_USA <- tag(L211.ResReserveTechInvestmentInput_USA, "Korea reserve investment tracking inputs", "mixed",
       "Retain GCAM resource investment assumptions and capital-energy tracking", c(P, L))
    L211.ResReserveTechShrwt_fossil_USA <- tag(L211.ResReserveTechShrwt_fossil_USA, "Korea fossil reserve technology share weights", "unitless",
       "Copy national share weights", c(P, "L210.ResTechShrwt"))
    L211.Sector_prod_USA <- tag(L211.Sector_prod_USA, "Korea fossil production sectors", "unitless",
       "National aggregation and province supply sectors", c(P, F, S))
    L211.Subsector_prod_USA <- tag(L211.Subsector_prod_USA, "Korea province fossil subsector logit", "unitless",
       "Province production subsectors", c(P, S))
    L211.SubsShrwtFlt_USA <- tag(L211.SubsShrwtFlt_USA, "Korea province subsector share weights", "unitless",
       "Calibrated by GCAM", c(P, S))
    L211.SubsInterpRule_USA <- tag(L211.SubsInterpRule_USA, "Korea fossil subsector interpolation rules", "unitless",
       "Single Korea national production subsector per fuel", c(P, S, I, "gcam-usa/A10.subsector_interp_states"))
    L211.TechShrwt_USA <- tag(L211.TechShrwt_USA, "Korea province production technology share weights", "unitless",
       "Retain original pass-through technology calibration", c(P, S))
    L211.TechCoef_USA <- tag(L211.TechCoef_USA, "Korea province production technology coefficients", "unitless",
       "Pass-through of province resources with coefficient 1", c(P, S))
    L211.TechCal_USA <- tag(L211.TechCal_USA, "Korea province fossil technology calibration", "EJ",
       "Positive historical production from L111", P)
    L211.TFFSubsectorLogit <- tag(L211.TFFSubsectorLogit, "Korea national fossil subsector logit", "unitless",
       "One national production aggregation per fuel", G)
    L211.TFFTechProduction_USA <- tag(L211.TFFTechProduction_USA, "Korea national fossil pass-through production", "EJ",
       "Aggregate calibrated province production into South Korea", P)
    L211.TFFTechCoef_USA <- tag(L211.TFFTechCoef_USA, "Korea national fossil pass-through coefficients", "unitless",
       "Unit production coefficient and province input market", P)
    L211.TFFTechShrwtInterp_USA <- tag(L211.TFFTechShrwtInterp_USA, "Korea national fossil technology interpolation", "unitless",
       "Retain original fixed future technology share-weight rule", P)
    L211.ResTechCoef_USA <- tag(L211.ResTechCoef_USA, "Korea unconventional heavy oil production inputs", "unitless",
       "Empty if no unconventional heavy oil resources in L111", c(C, M, "gcam-usa/A21.globalrsrctech_coef_USA")) %>%
       add_legacy_name("L211.ResTechCoef")
    L211.DeleteRsrc_fos_USA <- tag(L211.DeleteRsrc_fos_USA, "Delete existing South Korea fossil resources", "unitless",
       "Replace national resource extraction by province resource sectors", P)

    return_data(L211.PrimaryCO2Coef_USA,
                L211.Rsrc_F_USA,
                L211.RsrcPrice_F_USA,
                L211.RsrcCalProd_USA,
                L211.RsrcTechChange_USA,
                L211.RsrcCurves_fos_USA,
                L211.ResSubresourceProdLifetime_USA,
                L211.SubresourcePriceAdder_USA,
                L211.ReserveCalReserve_USA,
                L211.ResReserveTechLifetime_USA,
                L211.ResReserveTechDeclinePhase_USA,
                L211.ResReserveTechProfitShutdown_USA,
                L211.ResReserveTechInvestmentInput_USA,
                L211.ResReserveTechShrwt_fossil_USA,
                L211.Sector_prod_USA,
                L211.Subsector_prod_USA,
                L211.SubsShrwtFlt_USA,
                L211.SubsInterpRule_USA,
                L211.TechShrwt_USA,
                L211.TechCoef_USA,
                L211.TechCal_USA,
                L211.TFFSubsectorLogit,
                L211.TFFTechProduction_USA,
                L211.TFFTechCoef_USA,
                L211.TFFTechShrwtInterp_USA,
                L211.ResTechCoef_USA,
                L211.DeleteRsrc_fos_USA)

  } else {
    stop("Unknown command")
  }
}
