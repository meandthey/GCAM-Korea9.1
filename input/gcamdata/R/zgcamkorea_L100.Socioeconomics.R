# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea adaptation for the existing GCAM-USA L100 interface.

#' module_gcamusa_L100.Socioeconomics
#'
#' Prepare historical and projected socioeconomic data for Korean provinces.
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depending on command, input names, output names, or the three
#'   legacy L100 socioeconomic outputs.
#' @details The legacy state column and output names are intentionally retained
#'   for compatibility with existing downstream GCAM-USA chunks.
#' @importFrom dplyr arrange bind_rows filter group_by left_join mutate rename select ungroup
#' @importFrom tidyr complete nesting
module_gcamkorea_L100.Socioeconomics <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "gcam-usa/states_subregions",
             FILE = "gcam-usa/gcamkor_Census_pop",
             FILE = "gcam-usa/gcamkor_KOR_GRDP_85_23_15KRW_province",
             FILE = "gcam-usa/gcamkor_SSP2_pop_province",
             FILE = "gcam-usa/gcamkor_SSP2_pcGDP_ratio_province",
             "L102.pcgdp_thous90USD_Scen_R_Y"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c("L100.pcGDP_thous90usd_state",
             "L100.GDP_mil90usd_state",
             "L100.Pop_thous_state"))
  } else if(command == driver.MAKE) {
    state <- state_name <- province <- province_name <- year <- value <-
      Area <- pop <- projection <- SSP <- pcGDPratio <- anchor_pop <-
      anchor_projection <- anchor_pcGDP <- pcGDP <- GDP <- GCAM_region_ID <-
      scenario <- NULL  # silence package check

    all_data <- list(...)[[1]]

    # Constants in R/constants.R (not preprocessing/common.R):
    # gcamkorea.KOR_CODE <- 28
    # gcamkorea.Won15ToUSD15 <- 1131.16
    if (!exists("gcamkorea.KOR_CODE") || !exists("gcamkorea.Won15ToUSD15")) {
      stop("Define gcamkorea.KOR_CODE and gcamkorea.Won15ToUSD15 in constants.R.")
    }
    stopifnot(length(gcamkorea.KOR_CODE) == 1L,
              gcamkorea.KOR_CODE == 28,
              length(gcamkorea.Won15ToUSD15) == 1L,
              is.finite(gcamkorea.Won15ToUSD15),
              gcamkorea.Won15ToUSD15 > 0)

    # ================================================================
    # 1. Load Korean input data; retain the GCAM-USA interface at output.
    # ================================================================
    states_subregions <- get_data(all_data, "gcam-usa/states_subregions")
    Census_pop <- get_data(all_data, "gcam-usa/gcamkor_Census_pop") %>%
      gather_years("pop") %>%
      select(state, year, pop) %>%
      mutate(year = as.integer(year))
    KOR_GRDP <- get_data(all_data, "gcam-usa/gcamkor_KOR_GRDP_85_23_15KRW_province") %>%
      gather_years() %>%
      mutate(year = as.integer(year))
    KOR_pop_projection <- get_data(all_data, "gcam-usa/gcamkor_SSP2_pop_province")
    KOR_pcGDP_ratio <- get_data(all_data, "gcam-usa/gcamkor_SSP2_pcGDP_ratio_province")
    national_pcGDP <- get_data(all_data, "L102.pcgdp_thous90USD_Scen_R_Y")

    province_codes <- as.character(states_subregions$state)
    stopifnot(length(province_codes) == 17L, !anyNA(province_codes),
              all(nzchar(province_codes)), !anyDuplicated(province_codes),
              !anyNA(states_subregions$state_name),
              all(nzchar(states_subregions$state_name)),
              !anyDuplicated(states_subregions$state_name))

    # Validate complete unique province-year panels with strictly positive
    # values. Fail early rather than silently propagating invalid inputs.
    check_panel <- function(data, years, column, label) {
      keys <- data.frame(state = as.character(data$state),
                         year = as.integer(data$year),
                         stringsAsFactors = FALSE)
      if (anyNA(keys) || anyDuplicated(keys) ||
          nrow(keys) != length(province_codes) * length(years) ||
          !setequal(keys$state, province_codes) ||
          !setequal(keys$year, years) ||
          !is.numeric(data[[column]]) ||
          any(!is.finite(data[[column]])) || any(data[[column]] <= 0)) {
        stop("Invalid or incomplete province-year data: ", label)
      }
      invisible(TRUE)
    }

    first_model_year <- min(HISTORICAL_YEARS)
    last_model_year <- max(FUTURE_YEARS)
    history_end <- max(Census_pop$year)
    if (history_end < FINAL_HISTORICAL_YEAR ||
        history_end != max(KOR_GRDP$year) ||
        history_end >= gcamusa.SE_NEAR_TERM_YEAR) {
      stop("Population and GRDP history must end in the same year, ",
           "at least FINAL_HISTORICAL_YEAR and before the near-term GDP anchor.")
    }

    # ================================================================
    # 2. Population: observed through 2023, then apply annual projection
    #    growth relative to the last historical year.
    # ================================================================
    pop_hist_years <- seq(min(Census_pop$year), history_end)
    if (min(pop_hist_years) > first_model_year) {
      stop("Korean historical population must cover the first model year.")
    }
    check_panel(Census_pop, pop_hist_years, "pop", "historical population")

    KOR_pop_projection %>%
      filter(SSP == 2) %>%
      select(-province_name, -SSP) %>%
      rename(state = province) %>%
      gather_years("projection") %>%
      mutate(year = as.integer(year)) %>%
      select(state, year, projection) %>%
      filter(year >= history_end, year <= last_model_year) %>%
      arrange(state, year) -> pop_projection

    check_panel(pop_projection, seq(history_end, last_model_year),
                "projection", "KOSIS-medium/SSP2 population projection")

    # Keep population levels from Census_pop, and inherit the changes
    # (not absolute levels) from the independent KOSIS/SSP2 projection.
    # The 2023 anchor avoids replacing an observed value with a projected one.
    pop_anchors <- Census_pop %>%
      filter(year == history_end) %>%
      select(state, anchor_pop = pop)
    projection_anchors <- pop_projection %>%
      filter(year == history_end) %>%
      select(state, anchor_projection = projection)

    pop_projection %>%
      filter(year > history_end) %>%
      left_join_error_no_match(pop_anchors, by = "state") %>%
      left_join_error_no_match(projection_anchors, by = "state") %>%
      mutate(pop = as.numeric(anchor_pop) * (projection / anchor_projection)) %>%
      select(state, year, pop) -> pop_future

    Census_pop %>%
      bind_rows(pop_future) %>%
      mutate(value = round(pop * CONV_ONES_THOUS, socioeconomics.POP_DIGITS)) %>%
      select(state, year, value) %>%
      arrange(state, year) -> L100.Pop_thous_state

    check_panel(L100.Pop_thous_state, seq(min(pop_hist_years), last_model_year),
                "value", "L100.Pop_thous_state")

    # ================================================================
    # 3. Historical GRDP: 2015 million KRW -> 1990 million USD (MER).
    # ================================================================
    KOR_GRDP %>%
      left_join_error_no_match(states_subregions %>% select(state, state_name),
                               by = c("Area" = "state_name")) %>%
      select(state, year, value) %>%
      arrange(state, year) -> GRDP_observed

    check_panel(GRDP_observed, seq(min(GRDP_observed$year), history_end),
                "value", "Korean GRDP input")

    # PROVISIONAL: the input starts in 1985. Carry the 1985 value backward
    # to 1971 (rule=2), pending a defensible historical backcast.
    # The 2023 input is also provisional (2022 carried forward).
    GRDP_observed %>%
      group_by(state) %>%
      complete(year = seq(first_model_year, history_end)) %>%
      arrange(year, .by_group = TRUE) %>%
      mutate(value = stats::approx(year, value, xout = year, rule = 2)$y) %>%
      ungroup() %>%
      filter(year >= first_model_year, year <= history_end) %>%
      mutate(value = value / gcamkorea.Won15ToUSD15 * gdp_deflator(1990, 2015)) %>%
      arrange(state, year) -> L100.GDP_hist_90USD_state

    check_panel(L100.GDP_hist_90USD_state, seq(first_model_year, history_end),
                "value", "historical GRDP in 1990 USD")

    # million USD / thousand people = thousand USD/person.
    L100.GDP_hist_90USD_state %>%
      left_join_error_no_match(L100.Pop_thous_state %>%
                                 rename(pop = value),
                               by = c("state", "year")) %>%
      mutate(value = value / pop) %>%
      select(state, year, value) %>%
      arrange(state, year) -> L100.pcGDP_thous90usd_state

    check_panel(L100.pcGDP_thous90usd_state, seq(first_model_year, history_end),
                "value", "historical per-capita GRDP")

    # ================================================================
    # 4. Project per-capita GDP growth: historical anchor, 2030-2050
    #    Korean input ratios, and convergence to the national 2100 ratio.
    # ================================================================
    L100.pcGDP_thous90usd_state %>%
      group_by(state) %>%
      arrange(year, .by_group = TRUE) %>%
      mutate(pcGDPratio = value / dplyr::lag(value)) %>%
      ungroup() %>%
      filter(year == history_end) %>%
      select(state, year, pcGDPratio) -> pcGDP_hist_anchor

    check_panel(pcGDP_hist_anchor, history_end, "pcGDPratio",
                "last historical per-capita GDP growth")

    KOR_pcGDP_ratio %>%
      rename(state = province) %>%
      mutate(year = as.integer(year)) %>%
      select(state, year, pcGDPratio) %>%
      filter(year >= gcamusa.SE_NEAR_TERM_YEAR, year <= 2050L) %>%
      arrange(state, year) -> pcGDP_province_ratio

    check_panel(pcGDP_province_ratio, seq(gcamusa.SE_NEAR_TERM_YEAR, 2050L),
                "pcGDPratio", "Korean near-term per-capita GDP growth")

    national_pcGDP %>%
      filter(GCAM_region_ID == gcamkorea.KOR_CODE,
             scenario == "SSP2",
             year %in% c(last_model_year - 1L, last_model_year)) %>%
      arrange(year) -> pcGDP_national_end

    stopifnot(nrow(pcGDP_national_end) == 2L,
              identical(as.integer(pcGDP_national_end$year),
                        as.integer(c(last_model_year - 1L, last_model_year))),
              all(is.finite(pcGDP_national_end$value)),
              all(pcGDP_national_end$value > 0))
    end_ratio <- pcGDP_national_end$value[2] / pcGDP_national_end$value[1]
    pcGDP_long_anchor <- data.frame(state = province_codes,
                                    year = last_model_year,
                                    pcGDPratio = end_ratio,
                                    stringsAsFactors = FALSE)

    pcGDP_hist_anchor %>%
      bind_rows(pcGDP_province_ratio, pcGDP_long_anchor) %>%
      group_by(state) %>%
      complete(year = seq(history_end, last_model_year)) %>%
      arrange(year, .by_group = TRUE) %>%
      mutate(pcGDPratio = round(stats::approx(year, pcGDPratio,
                                             xout = year, rule = 2)$y,
                                socioeconomics.LABOR_PRODUCTIVITY_DIGITS)) %>%
      ungroup() %>%
      filter(year > history_end) %>%
      select(state, year, pcGDPratio) -> pcGDP_future_ratio

    check_panel(pcGDP_future_ratio, seq(history_end + 1L, last_model_year),
                "pcGDPratio", "future per-capita GDP growth")

    # ================================================================
    # 5. Future GDP = population * compounded per-capita GDP.
    #    Equivalent to the original iterative annual GDP calculation.
    # ================================================================
    pcGDP_anchors <- L100.pcGDP_thous90usd_state %>%
      filter(year == history_end) %>%
      select(state, anchor_pcGDP = value)

    pcGDP_future_ratio %>%
      left_join_error_no_match(pcGDP_anchors, by = "state") %>%
      group_by(state) %>%
      arrange(year, .by_group = TRUE) %>%
      mutate(pcGDP = anchor_pcGDP * cumprod(pcGDPratio)) %>%
      ungroup() %>%
      left_join_error_no_match(L100.Pop_thous_state %>%
                                 rename(pop = value),
                               by = c("state", "year")) %>%
      mutate(value = pop * pcGDP) %>%
      select(state, year, value) -> GDP_future

    L100.GDP_hist_90USD_state %>%
      bind_rows(GDP_future) %>%
      select(state, year, value) %>%
      arrange(state, year) -> L100.GDP_mil90usd_state

    check_panel(L100.GDP_mil90usd_state, seq(first_model_year, last_model_year),
                "value", "L100.GDP_mil90usd_state")

    # ================================================================
    # 6. Output metadata and legacy names.
    # ================================================================
    L100.Pop_thous_state %>%
      add_title("Population by Korean province") %>%
      add_units("thousand persons") %>%
      add_comments("Historical population and future KOSIS-medium/SSP2 growth anchored to last historical year; provisional historical backcast.") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_Census_pop",
                     "gcam-usa/gcamkor_SSP2_pop_province") %>%
      add_legacy_name("L100.Pop_thous_state") ->
      L100.Pop_thous_state

    L100.pcGDP_thous90usd_state %>%
      add_title("Historical per-capita GRDP by Korean province") %>%
      add_units("thousand 1990 USD per capita") %>%
      add_comments("Provisional MER conversion and GRDP backcast; 2023 GRDP equals 2022.") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_Census_pop",
                     "gcam-usa/gcamkor_KOR_GRDP_85_23_15KRW_province") %>%
      add_legacy_name("L100.pcGDP_thous90usd_state") ->
      L100.pcGDP_thous90usd_state

    L100.GDP_mil90usd_state %>%
      add_title("Historical and projected GDP by Korean province") %>%
      add_units("million 1990 USD") %>%
      add_comments("Provisional common SSP2 per-capita GDP growth across provinces; national 2100 growth anchor. No national GDP total normalization.") %>%
      same_precursors_as(L100.pcGDP_thous90usd_state) %>%
      add_precursors("gcam-usa/gcamkor_SSP2_pop_province",
                     "gcam-usa/gcamkor_SSP2_pcGDP_ratio_province",
                     "L102.pcgdp_thous90USD_Scen_R_Y") %>%
      add_legacy_name("L100.GDP_mil90usd_state") ->
      L100.GDP_mil90usd_state

    return_data(L100.pcGDP_thous90usd_state, L100.GDP_mil90usd_state,
                L100.Pop_thous_state)
  } else {
    stop("Unknown command")
  }
}
