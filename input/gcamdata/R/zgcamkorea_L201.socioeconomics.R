# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_gcamkorea_L201.socioeconomics
#'
#' Population, GDP, labor and capital market specifications for GCAM-Korea.
#' The module uses the GCAM-Korea name; legacy input and output keys are retained
#' for compatibility with the original GCAM 9.1 data system and XML modules.
#'
#' @param command API command to execute
#' @param ... Other optional parameters depending on command.
#' @return Declared input names, declared output names, or all 12 output
#' tibbles when command is MAKE.
#' @importFrom dplyr filter lag mutate select rename
#' @author RLH October 2017; adapted for GCAM-Korea
module_gcamkorea_L201.socioeconomics <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c("L100.Pop_thous_state",
             "L100.GDP_mil90usd_state",
             FILE = "socioeconomics/gcam_macro_nested_CES_function",
             FILE = "gcam-usa/states_subregions",
             "L201.Labor_Rsrc_price"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c("L201.Pop_GCAMUSA",
             "L201.GDP_GCAMUSA",
             "L201.Pop_national_updated_USA",
             "L201.GDP_national_updated_USA",
             "L201.DeleteNestedCESMacro_USA",
             "L201.LaborMaterials_UnlimitRsrc_USA",
             "L201.LaborMaterials_UnlimitRsrcPrice_USA",
             "L201.DeleteRsrc_USA",
             "L201.BasePriceIgnoreRegion_USA",
             "L201.CapResource_USA",
             "L201.CapResourcePrice_USA",
             "L201.CapitalLink_USA"))
  } else if(command == driver.MAKE) {

    # silence package checks
    year <- value <- state <- totalPop <- baseGDP <- iso <- growth <- timestep <- region <-
      GDP <- pop <- laborproductivity <- fn.name <- resource <- price <- unlimited.resource <-
      ignore.region <- linked.ghg.policy <- output.unit <- price.unit <- col <- grid_region <- PADD <- NULL

    all_data <- list(...)[[1]]

    # Load required inputs
    L100.Pop_thous_state <- get_data(all_data, "L100.Pop_thous_state", strip_attributes = TRUE)
    L100.GDP_mil90usd_state <- get_data(all_data, "L100.GDP_mil90usd_state", strip_attributes = TRUE)
    gcam_macro_nested_CES_function <- get_data(all_data, "socioeconomics/gcam_macro_nested_CES_function", strip_attributes = TRUE)
    states_subregions <- get_data(all_data, "gcam-usa/states_subregions", strip_attributes = TRUE)
    L201.Labor_Rsrc_price <- get_data(all_data, "L201.Labor_Rsrc_price", strip_attributes = TRUE)

    # ===================================================
    # 1. GCAM-Korea region definition and input validation
    # ===================================================
    # state is the legacy input column; new local variables use province.
    # Read the province list from the same mapping used by L100.
    if (!exists("gcamkorea.KOR_REGION", inherits = TRUE)) {
      stop("Define gcamkorea.KOR_REGION in constants.R.")
    }
    if (!identical(gcamkorea.KOR_REGION, "South Korea")) {
      stop("gcamkorea.KOR_REGION must match the GCAM region name: South Korea.")
    }

    required_mapping_columns <- c("state", "grid_region", "PADD")
    if (!all(required_mapping_columns %in% names(states_subregions))) {
      stop("states_subregions must contain state, grid_region and PADD.")
    }
    provinces <- as.character(states_subregions$state)
    if (length(provinces) != 17L || anyNA(provinces) ||
        any(!nzchar(trimws(provinces))) || anyDuplicated(provinces) ||
        any(provinces != trimws(provinces)) ||
        gcamkorea.KOR_REGION %in% provinces) {
      stop("states_subregions must contain 17 unique Korean province codes.")
    }

    check_province_panel <- function(data, label) {
      if (!all(c("state", "year", "value") %in% names(data))) {
        stop("Missing state, year or value column in ", label)
      }
      panel <- data[data$year %in% MODEL_YEARS, , drop = FALSE]
      keys <- panel[c("state", "year")]
      if (anyNA(keys) || anyDuplicated(keys) ||
          !setequal(as.character(panel$state), provinces) ||
          !setequal(panel$year, MODEL_YEARS) ||
          nrow(panel) != length(provinces) * length(MODEL_YEARS) ||
          !is.numeric(panel$value) || any(!is.finite(panel$value)) ||
          any(panel$value <= 0)) {
        stop("Invalid or incomplete province-model-year data: ", label)
      }
      invisible(TRUE)
    }

    check_province_panel(L100.Pop_thous_state, "L100.Pop_thous_state")
    check_province_panel(L100.GDP_mil90usd_state, "L100.GDP_mil90usd_state")

    # ===================================================
    # 2. Population and GDP for model years
    # Grid-region socioeconomics are handled separately in L223.electricity.
    # ===================================================

    # L201.Pop_GCAMUSA: Population by Korean province
    L201.Pop_GCAMUSA <- L100.Pop_thous_state %>%
      filter(year %in% MODEL_YEARS) %>%
      rename(totalPop = value,
             region = state) %>%
      mutate(totalPop = round(totalPop, socioeconomics.POP_DIGITS))

    # L201.GDP_GCAMUSA: Base GDP for GCAM-Korea scenario
    L201.GDP_GCAMUSA <- L100.GDP_mil90usd_state %>%
      filter(year %in% MODEL_YEARS) %>%
      rename(GDP = value,
             region = state) %>%
      mutate(GDP = round(GDP, socioeconomics.GDP_DIGITS))

    # Add South Korea national-region updates
    # Updated South Korea national population
    L201.Pop_GCAMUSA %>%
      group_by(year) %>%
      summarise(totalPop = sum(totalPop)) %>%
      ungroup() %>%
      mutate(totalPop = round(totalPop, socioeconomics.POP_DIGITS),
             region = gcamkorea.KOR_REGION) %>%
      select(region, year, totalPop) -> L201.Pop_national_updated_USA

    # Updated South Korea national base GDP
    L201.GDP_GCAMUSA %>%
      group_by(year) %>%
      summarise(GDP = sum(GDP)) %>%
      ungroup() %>%
      mutate(GDP = round(GDP, socioeconomics.GDP_DIGITS),
             region = gcamkorea.KOR_REGION) %>%
      select(region, year, GDP) -> L201.GDP_national_updated_USA


    # ===================================================
    # 3. National macroeconomy and labor resource
    # ===================================================
    # Follow the original GCAM-USA subregional architecture: remove the
    # national nested CES function for the disaggregated country.
    # Only delete function names actually defined for South Korea.
    gcam_macro_nested_CES_function %>%
      filter(region == gcamkorea.KOR_REGION) %>%
      distinct(region, fn.name) %>%
      select(region, fn.name) ->
      L201.DeleteNestedCESMacro_USA

    if (nrow(L201.DeleteNestedCESMacro_USA) == 0L ||
        anyNA(L201.DeleteNestedCESMacro_USA$fn.name)) {
      stop("No valid nested CES function found for South Korea.")
    }

    # Use South Korea's national Labor_Materials price from the unchanged
    # GCAM-Global socioeconomic module (not province-specific wage data).
    korea_labor_price <- L201.Labor_Rsrc_price %>%
      filter(region == gcamkorea.KOR_REGION,
             resource == "Labor_Materials",
             year %in% MODEL_BASE_YEARS)

    if (!setequal(korea_labor_price$year, MODEL_BASE_YEARS) ||
        anyDuplicated(korea_labor_price$year) ||
        !is.numeric(korea_labor_price$price) ||
        any(!is.finite(korea_labor_price$price)) ||
        any(korea_labor_price$price <= 0) ||
        anyNA(korea_labor_price$output.unit) ||
        anyNA(korea_labor_price$price.unit) ||
        length(unique(korea_labor_price$output.unit)) != 1L ||
        length(unique(korea_labor_price$price.unit)) != 1L) {
      stop("Invalid or incomplete South Korea Labor_Materials base-year prices in L201.Labor_Rsrc_price.")
    }

    # National unlimited labor resource, using the original input units.
    korea_labor_price %>%
      distinct(region, unlimited.resource = resource, output.unit, price.unit) %>%
      mutate(market = region) ->
      L201.LaborMaterials_UnlimitRsrc_USA

    # Preserve GCAM-USA price interpolation and constant extrapolation rule.
    korea_labor_price %>%
      select(region, unlimited.resource = resource, year, price) %>%
      complete(nesting(region, unlimited.resource),
               year = MODEL_YEARS) %>%
      group_by(region, unlimited.resource) %>%
      mutate(price = approx_fun(year, price, rule = 2)) %>%
      ungroup() ->
      L201.LaborMaterials_UnlimitRsrcPrice_USA

    if (nrow(L201.LaborMaterials_UnlimitRsrcPrice_USA) != length(MODEL_YEARS) ||
        any(!is.finite(L201.LaborMaterials_UnlimitRsrcPrice_USA$price)) ||
        any(L201.LaborMaterials_UnlimitRsrcPrice_USA$price <= 0)) {
      stop("Invalid South Korea Labor_Materials model-year prices after interpolation.")
    }

    # L201.DeleteRsrc_USA: delete existing national capital and labor resources.
    tibble(region = gcamkorea.KOR_REGION,
           resource = c("capital", "Labor_Materials")) ->
      L201.DeleteRsrc_USA

    # ===================================================
    # 4. Base-price ignore regions
    # ===================================================
    # Preserve legacy grid_region and PADD columns. Use configured Korean
    # groupings, omitting missing/blank placeholders. Their final design
    # will be reviewed during the electricity and fuel-market modules.
    states_subregions %>%
      select(state, grid_region, PADD) %>%
      mutate(state = as.character(state),
             grid_region = as.character(grid_region),
             PADD = as.character(PADD)) %>%
      tidyr::gather(col, ignore.region) %>%
      mutate(ignore.region = trimws(ignore.region)) %>%
      filter(!is.na(ignore.region), nzchar(ignore.region)) %>%
      select(ignore.region) %>%
      bind_rows(tibble(ignore.region = gcamkorea.KOR_REGION), .) %>%
      distinct(ignore.region) ->
      L201.BasePriceIgnoreRegion_USA

    # ===================================================
    # 5. Capital resources, prices and links
    # ===================================================
    # L201.CapResource_USA: unlimited resource "capital" for South Korea + all provinces
    # using same units as L281.CapResource
    tibble(region = c(gcamkorea.KOR_REGION, provinces)) %>%
      mutate(unlimited.resource = socioeconomics.CAPITAL_MARKET_NAME,
             output.unit = "billion 1975$ per timestep",
             price.unit = "rate",
             market = region) ->
      L201.CapResource_USA

    # L201.CapResourcePrice_USA: price for capital resource = DEFAULT_INTEREST_RATE for all MODEL_YEARS
    tibble(region = c(gcamkorea.KOR_REGION, provinces)) %>%
      repeat_add_columns(tibble(year = MODEL_YEARS)) %>%
      mutate(unlimited.resource = socioeconomics.CAPITAL_MARKET_NAME,
             price = socioeconomics.DEFAULT_INTEREST_RATE) %>%
      select(region, unlimited.resource, year, price) ->
      L201.CapResourcePrice_USA

    # L201.CapitalLink_USA: capital links for Korean provinces (similar to L281.CapitalLink)
    L201.CapitalLink_USA <- tibble(region = provinces) %>%
      mutate(price.adjust = 1,
             demand.adjust = 1,
             market = region,
             linked.policy = socioeconomics.CAPITAL_MARKET_NAME,
             output.unit = "billion 1975$ per timestep",
             price.unit = "rate") %>%
      repeat_add_columns(tibble(linked.ghg.policy = c(
        socioeconomics.EN_CAPITAL_MARKET_NAME,
        socioeconomics.EN_DURABLE_MARKET_NAME)))

    # ===================================================

    # 6. Produce output metadata and return
    # Legacy USA output names are retained for downstream compatibility.
    # Produce outputs
    L201.Pop_GCAMUSA %>%
      add_title("Population by Korean province") %>%
      add_units("thousand persons") %>%
      add_comments("Data from L100.Pop_thous_state") %>%
      add_legacy_name("L201.Pop_GCAMUSA") %>%
      add_precursors("L100.Pop_thous_state") ->
      L201.Pop_GCAMUSA

    L201.GDP_GCAMUSA %>%
      add_title("GDP by Korean province and year") %>%
      add_units("million 1990 USD") %>%
      add_comments("Data from L100.GDP_mil90usd_state") %>%
      add_comments("Base GDP used in fixed or calibrated GDP modes") %>%
      add_comments("When in open GDP mode the actual GDP in modeled years may differ.") %>%
      add_precursors("L100.GDP_mil90usd_state") ->
      L201.GDP_GCAMUSA

    L201.Pop_national_updated_USA %>%
      add_title("Updated South Korea population, consistent with sum of provinces") %>%
      add_units("thousand persons") %>%
      add_comments("Updates South Korea national population to match the 17-province total") %>%
      add_legacy_name("L2011.Pop_updated_USA_national") %>%
      same_precursors_as("L201.Pop_GCAMUSA") ->
      L201.Pop_national_updated_USA

    L201.GDP_national_updated_USA %>%
      add_title("Updated South Korea base GDP, consistent with sum of provinces") %>%
      add_units("million 1990 USD") %>%
      add_comments("Updates South Korea national GDP to match the 17-province total") %>%
      same_precursors_as("L201.GDP_GCAMUSA") ->
      L201.GDP_national_updated_USA

    L201.DeleteNestedCESMacro_USA %>%
      add_title("Delete nested CES macro function for South Korea") %>%
      add_units("NA") %>%
      add_comments("Retains the GCAM-USA approach for a disaggregated national region") %>%
      add_precursors("socioeconomics/gcam_macro_nested_CES_function") ->
      L201.DeleteNestedCESMacro_USA

    L201.LaborMaterials_UnlimitRsrc_USA %>%
      add_title("Unlimited resource definition for Labor_Materials in South Korea") %>%
      add_units("NA") %>%
      add_comments("Labor_Materials unlimited resource for South Korea") %>%
      add_precursors("L201.Labor_Rsrc_price") ->
      L201.LaborMaterials_UnlimitRsrc_USA

    L201.LaborMaterials_UnlimitRsrcPrice_USA %>%
      add_title("Price for Labor_Materials unlimited resource in South Korea") %>%
      add_units("1990$/pers") %>%
      add_comments("Prices from L201.Labor_Rsrc_price for base years, held constant for future years") %>%
      add_precursors("L201.Labor_Rsrc_price") ->
      L201.LaborMaterials_UnlimitRsrcPrice_USA

    L201.DeleteRsrc_USA %>%
      add_title("Delete existing capital and Labor_Materials resources from South Korea") %>%
      add_units("NA") %>%
      add_comments("Replaced by resource settings for the disaggregated Korean region") %>%
      add_precursors("L201.Labor_Rsrc_price") ->
      L201.DeleteRsrc_USA

    L201.BasePriceIgnoreRegion_USA %>%
      add_title("Regions to ignore in base price calculation for GCAM-Korea") %>%
      add_units("NA") %>%
      add_comments("South Korea and distinct nonblank province, grid_region and PADD values") %>%
      add_precursors("gcam-usa/states_subregions") ->
      L201.BasePriceIgnoreRegion_USA

    L201.CapResource_USA %>%
      add_title("Capital unlimited resource for South Korea and all provinces") %>%
      add_units("NA") %>%
      add_comments("Capital resource definition for South Korea and 17 provinces") %>%
      add_precursors("gcam-usa/states_subregions") ->
      L201.CapResource_USA

    L201.CapResourcePrice_USA %>%
      add_title("Capital resource price for South Korea and all provinces") %>%
      add_units("rate") %>%
      add_comments("Price set to DEFAULT_INTEREST_RATE for all model years") %>%
      add_precursors("gcam-usa/states_subregions") ->
      L201.CapResourcePrice_USA

    L201.CapitalLink_USA %>%
      add_title("Capital link for GCAM-Korea provinces") %>%
      add_units("NA") %>%
      add_comments("Links energy and consumer durable capital markets to each province capital market") %>%
      add_precursors("gcam-usa/states_subregions") ->
      L201.CapitalLink_USA


    return_data(L201.Pop_GCAMUSA,
                L201.GDP_GCAMUSA,
                L201.Pop_national_updated_USA,
                L201.GDP_national_updated_USA,
                L201.DeleteNestedCESMacro_USA,
                L201.LaborMaterials_UnlimitRsrc_USA,
                L201.LaborMaterials_UnlimitRsrcPrice_USA,
                L201.DeleteRsrc_USA,
                L201.BasePriceIgnoreRegion_USA,
                L201.CapResource_USA,
                L201.CapResourcePrice_USA,
                L201.CapitalLink_USA)
  } else {
    stop("Unknown command")
  }
}
