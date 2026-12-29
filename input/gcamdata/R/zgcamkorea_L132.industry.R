# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea 9.1 adaptation of zgcamusa_L132.industry.R.
# Replace the USA chunk; do not run both (identical legacy output names).
# National industrial energy is recomputed without EFW as in GCAM-USA.
# Cement and fertilizer are excluded from the general industry residual.
# No independent heat fuel: allocate national fuel inputs to heat instead.
# L101 provincial data are allocation profiles, not national energy totals.
# Biomass profile = renewables_and_others proxy; liquid energy profile may
# include non-energy uses. Feedstocks use a separate petroleum product proxy.
# CHP uses the industrial fuel shares for both input and output, not all-plant
# electricity generation. Coal feedstock uses naphtha shares provisionally.

#' module_gcamkorea_L132.industry
#' Allocate Korean historical industrial energy, CHP and feedstocks.
#' @param command Data system API command.
#' @param ... Other optional parameters.
#' @return Input/output declarations or four legacy L132 tibbles.
module_gcamkorea_L132.industry <- function(command, ...) {
  input_names <- c(FILE = "energy/mappings/enduse_fuel_aggregation",
                   FILE = "energy/mappings/enduse_sector_aggregation",
                   FILE = "gcam-usa/states_subregions",
                   FILE = "gcam-usa/gcamkor_industrial_feedstock_share_province",
                   "L101.inEIA_EJ_state_S_F",
                   "L122.in_EJ_state_refining_F",
                   "L121.in_EJ_R_unoil_F_Yh",
                   "L122.in_EJ_R_refining_F_Yh",
                   "L122.in_EJ_R_gasproc_F_Yh",
                   "L122.out_EJ_R_gasproc_F_Yh",
                   "L123.in_EJ_R_indchp_F_Yh",
                   "L123.out_EJ_R_indchp_F_Yh",
                   "L124.in_EJ_R_heat_F_Yh",
                   "L131.in_EJ_USA_Senduse_F_Yh_noEFW",
                   "L1321.in_EJ_R_cement_F_Y",
                   "L1321.in_EJ_R_indenergy_F_Yh",
                   "L131.share_R_Senduse_heat_Yh",
                   "L1322.in_EJ_R_indenergy_F_Yh",
                   "L1322.in_EJ_R_indfeed_F_Yh")
  output_names <- c("L132.in_EJ_state_indnochp_F",
                    "L132.in_EJ_state_indchp_F",
                    "L132.out_EJ_state_indchp_F",
                    "L132.in_EJ_state_indfeed_F")
  if (command == driver.DECLARE_INPUTS) {
    return(input_names)
  } else if (command == driver.DECLARE_OUTPUTS) {
    return(output_names)
  } else if (command == driver.MAKE) {
    all_data <- list(...)[[1]]
    GCAM_region_ID <- state <- province <- sector <- sector_agg <- fuel <-
      year <- value <- industry <- share <- initial <- heat_input <-
      deduction <- before <- after <- refinery <- raw_value <- adjusted <-
      denominator <- national_value <- allocated <- difference <- NULL

    stopifnot(exists("gcamkorea.KOR_CODE", inherits = TRUE),
              length(gcamkorea.KOR_CODE) == 1L, gcamkorea.KOR_CODE == 28)
    historical_years <- as.integer(HISTORICAL_YEARS)
    if (!identical(historical_years, 1971:2021)) {
      stop("KOR L132: feedstock shares prepared for 1971-2021.", call. = FALSE)
    }
    tolerance <- 1e-10
    negative_tolerance <- 1e-6 # Original L132 numerical cleanup threshold (EJ)
    chp_fuels <- c("biomass", "coal", "gas", "refined liquids")
    energy_fuels <- c(chp_fuels, "electricity")
    feed_fuels <- c("coal", "gas", "refined liquids")
    national_key <- c("sector", "fuel", "year")
    regional_key <- c("state", national_key)
    get <- function(name) get_data(all_data, name, strip_attributes = TRUE)
    require_columns <- function(x, cols, label) {
      if (!all(cols %in% names(x))) stop(label, ": missing columns: ",
          paste(setdiff(cols, names(x)), collapse = ", "), call. = FALSE)
    }
    check_numeric <- function(x, label) {
      if (!is.numeric(x) || anyNA(x) || any(!is.finite(x))) {
        stop(label, ": missing or nonfinite numeric values.", call. = FALSE)
      }
    }
    regions <- get("gcam-usa/states_subregions")
    require_columns(regions, "state", "states_subregions")
    provinces <- as.character(regions$state)
    stopifnot(length(provinces) == 17L, !anyNA(provinces),
              all(nzchar(provinces)), !anyDuplicated(provinces))

    # Validate only Korea's historical rows. National tables can be sparse.
    national <- function(name) {
      x <- get(name)

      # L121 unconventional oil input has no sector column.
      if (name == "L121.in_EJ_R_unoil_F_Yh" &&
          !"sector" %in% names(x)) {
        x <- dplyr::mutate(x, sector = "unconventional oil")
      }

      require_columns(x, c("GCAM_region_ID", national_key, "value"), name)
      x <- x %>% dplyr::ungroup() %>%
        dplyr::filter(GCAM_region_ID == gcamkorea.KOR_CODE,
                      year %in% historical_years) %>%
        dplyr::select(dplyr::all_of(c(national_key, "value")))
      check_numeric(x$value, name)
      if (anyNA(x[national_key]) || anyDuplicated(x[national_key])) {
        stop(name, ": invalid or duplicate Korean national keys.", call. = FALSE)
      }
      x
    }
    regional <- function(name) {
      x <- get(name)
      require_columns(x, c(regional_key, "value"), name)
      x <- x %>% dplyr::ungroup() %>%
        dplyr::filter(year %in% historical_years) %>%
        dplyr::select(dplyr::all_of(c(regional_key, "value")))
      check_numeric(x$value, name)
      if (anyNA(x[regional_key]) || anyDuplicated(x[regional_key]) ||
          !all(x$state %in% provinces)) stop(name, ": invalid provincial keys.", call. = FALSE)
      x
    }
    by_fuel_year <- function(x) {
      x %>% dplyr::group_by(fuel, year) %>%
        dplyr::summarise(value = sum(value), .groups = "drop")
    }
    zero_na <- function(x) { x[is.na(x)] <- 0; x }

    # ---- 1. National non-CHP industrial energy (EJ) -------------------------
    # As in USA L132, calculate rather than use global L1322 energy directly:
    # L131 no-EFW + fuel inputs to industrial heat - six upstream deductions.
    enduse <- national("L131.in_EJ_USA_Senduse_F_Yh_noEFW") %>%
      dplyr::filter(grepl("industry", sector), !grepl("feedstocks", sector), fuel != "heat")
    if (!nrow(enduse)) stop("KOR L132: no national industrial energy rows.")
    fuel_map <- get("energy/mappings/enduse_fuel_aggregation") %>%
      dplyr::select(fuel, industry)
    sector_map <- get("energy/mappings/enduse_sector_aggregation") %>%
      dplyr::select(sector, sector_agg)
    stopifnot(!anyDuplicated(fuel_map$fuel), !anyDuplicated(sector_map$sector))
    enduse <- enduse %>% dplyr::left_join(fuel_map, by = "fuel") %>%
      dplyr::left_join(sector_map, by = "sector")
    if (anyNA(enduse$industry) || any(!nzchar(enduse$industry)) ||
        anyNA(enduse$sector_agg) || any(enduse$sector_agg != "in_industry_energy")) {
      stop("KOR L132: unmapped national industry fuel or sector.", call. = FALSE)
    }
    initial_energy <- enduse %>% dplyr::transmute(fuel = industry, year, value) %>%
      by_fuel_year() %>% dplyr::rename(initial = value)

    # Each national difference is matched by the original sector/fuel/year keys.
    matched_difference <- function(a, b, label) {
      x <- dplyr::left_join(dplyr::rename(a, before = value),
                           dplyr::rename(b, after = value), by = national_key)
      if (anyNA(x$after)) stop(label, ": missing matching national output.", call. = FALSE)
      x %>% dplyr::transmute(sector, fuel, year, value = before - after)
    }
    unoil <- national("L121.in_EJ_R_unoil_F_Yh") %>% dplyr::filter(fuel == "gas")
    gasproc <- matched_difference(
      national("L122.in_EJ_R_gasproc_F_Yh") %>% dplyr::filter(fuel == "gas"),
      national("L122.out_EJ_R_gasproc_F_Yh") %>% dplyr::filter(fuel == "gas"),
      "Gas processing")
    refining <- national("L122.in_EJ_R_refining_F_Yh") %>%
      dplyr::filter(fuel %in% c("gas", "coal"), !grepl("oil refining", sector))
    chp_input <- national("L123.in_EJ_R_indchp_F_Yh")
    chp_output <- national("L123.out_EJ_R_indchp_F_Yh")
    cement <- national("L1321.in_EJ_R_cement_F_Y")
    fertilizer <- matched_difference(national("L1321.in_EJ_R_indenergy_F_Yh"),
                                     national("L1322.in_EJ_R_indenergy_F_Yh"),
                                     "Fertilizer energy deduction")
    deductions <- dplyr::bind_rows(unoil, gasproc, refining, chp_input, cement, fertilizer) %>%
      by_fuel_year() %>% dplyr::rename(deduction = value)

    heat_shares <- national("L131.share_R_Senduse_heat_Yh") %>%
      dplyr::filter(grepl("industry", sector), fuel == "heat") %>%
      dplyr::group_by(year) %>% dplyr::summarise(share = sum(value), .groups = "drop")
    if (any(heat_shares$share < -tolerance | heat_shares$share > 1 + tolerance)) {
      stop("KOR L132: invalid national industrial heat shares.", call. = FALSE)
    }
    heat <- national("L124.in_EJ_R_heat_F_Yh") %>%
      dplyr::left_join(heat_shares, by = "year")
    if (any(is.na(heat$share) & abs(heat$value) > tolerance)) {
      stop("KOR L132: missing industrial heat share for nonzero heat input.", call. = FALSE)
    }
    heat <- heat %>% dplyr::mutate(value = value * zero_na(share)) %>%
      by_fuel_year() %>% dplyr::rename(heat_input = value)

    # Use the union of keys: do not lose a nonzero heat/deduction flow simply
    # because the initial end-use table lacks a corresponding fuel row.
    fuel_year_grid <- tidyr::expand_grid(fuel = energy_fuels, year = historical_years)
    accounting <- fuel_year_grid %>%
      dplyr::full_join(initial_energy, by = c("fuel", "year")) %>%
      dplyr::full_join(heat, by = c("fuel", "year")) %>%
      dplyr::full_join(deductions, by = c("fuel", "year")) %>%
      dplyr::mutate(initial = zero_na(initial), heat_input = zero_na(heat_input),
                    deduction = zero_na(deduction), value = initial + heat_input - deduction)
    unsupported <- accounting %>% dplyr::filter(!fuel %in% energy_fuels,
                      abs(initial) + abs(heat_input) + abs(deduction) > tolerance)
    if (nrow(unsupported)) {
      print(unsupported, n = Inf)
      stop("KOR L132: unsupported nonzero national industrial fuel flow.", call. = FALSE)
    }
    accounting <- accounting %>% dplyr::filter(fuel %in% energy_fuels)
    message("KOR L132: 2021 national non-CHP accounting (EJ):")
    print(dplyr::filter(accounting, year == 2021L), n = Inf)
    # Don't silently lose an actual energy deficit. Small numerical negatives
    # only are rounded to zero; larger ones require upstream accounting review.
    clean_nonnegative <- function(x, label) {
      bad <- x[x$value < -negative_tolerance, , drop = FALSE]
      if (nrow(bad)) {
        print(bad, n = Inf)
        stop(label, ": material negative national value; inspect accounting.", call. = FALSE)
      }
      if (any(x$value < 0)) message(label, ": small negative rounding correction (EJ) = ",
                                      sum(-x$value[x$value < 0]))
      x$value <- pmax(x$value, 0)
      x
    }
    # Apply the Original GCAM biomass correction rule.
    # See module_energy_L1321.cement.

    biomass_negative <- accounting$fuel == "biomass" &
      accounting$value < -negative_tolerance

    if (any(biomass_negative)) {

      biomass_adjustment <- sum(
        energy.MIN_IN_EJ_IND -
          accounting$value[biomass_negative]
      )

      message(
        "KOR L132: negative biomass rows corrected = ",
        sum(biomass_negative)
      )

      message(
        "KOR L132: minimum industrial biomass (EJ) = ",
        energy.MIN_IN_EJ_IND
      )

      message(
        "KOR L132: total biomass adjustment (EJ) = ",
        biomass_adjustment
      )

      accounting$value[biomass_negative] <-
        energy.MIN_IN_EJ_IND
    }

    accounting <- clean_nonnegative(
      accounting, "KOR L132 non-CHP"
    )
    nonchp <- accounting %>% dplyr::transmute(sector = "industry_energy", fuel, year, value)

    # ---- 2. Province-specific industrial fuel allocation profiles ----------
    # L101's renewables_and_others is only a spatial proxy for biomass.
    # Petroleum includes possible feedstock uses; not a pure combustion profile.
    # As in USA L132, subtract refinery electricity and gas from the industrial
    # provincial profile, floor at zero and report any clipped amounts. This
    # is an allocation adjustment only (not a second national deduction).
    source_fuels <- c("coal", "gas", "refined liquids", "electricity", "renewables_and_others")
    local <- regional("L101.inEIA_EJ_state_S_F") %>%
      dplyr::filter(sector == "industry", fuel %in% source_fuels) %>%
      dplyr::mutate(fuel = dplyr::if_else(fuel == "renewables_and_others", "biomass", fuel))
    expect_profile <- tidyr::expand_grid(state = provinces, fuel = energy_fuels, year = historical_years)
    local <- dplyr::left_join(expect_profile, dplyr::select(local, -sector),
                              by = c("state", "fuel", "year"))
    if (anyNA(local$value) || any(local$value < 0)) {
      stop("KOR L132: incomplete or negative L101 industrial allocation profiles.", call. = FALSE)
    }
    local_refining <- regional("L122.in_EJ_state_refining_F") %>%
      dplyr::filter(fuel %in% c("electricity", "gas")) %>%
      dplyr::group_by(state, fuel, year) %>%
      dplyr::summarise(refinery = sum(value), .groups = "drop")
    profiles <- local %>% dplyr::left_join(local_refining, by = c("state", "fuel", "year")) %>%
      dplyr::mutate(refinery = zero_na(refinery), raw_value = value - refinery,
                    adjusted = pmax(raw_value, 0))
    message("KOR L132: refinery profile adjustment, negative rows clipped = ",
            sum(profiles$raw_value < 0), "; amount over profile (EJ) = ",
            signif(sum(pmax(-profiles$raw_value, 0)), 8))
    # For zero fuel totals (if any), use the same-year combined industrial
    # consumption pattern. This is explicitly logged, never divide by zero.
    total_profile <- profiles %>% dplyr::group_by(state, year) %>%
      dplyr::summarise(value = sum(adjusted), .groups = "drop") %>%
      dplyr::group_by(year) %>% dplyr::mutate(share = value / sum(value)) %>%
      dplyr::ungroup() %>% dplyr::select(state, year, fallback = share)
    check_numeric(total_profile$fallback, "KOR L132 fallback industry profile")
    shares <- profiles %>% dplyr::group_by(fuel, year) %>%
      dplyr::mutate(denominator = sum(adjusted)) %>% dplyr::ungroup() %>%
      dplyr::left_join(total_profile, by = c("state", "year")) %>%
      dplyr::mutate(share = dplyr::if_else(denominator > 0,
                                         adjusted / pmax(denominator, .Machine$double.xmin), fallback))
    fallback_keys <- shares %>% dplyr::filter(denominator == 0) %>% dplyr::distinct(fuel, year)
    if (nrow(fallback_keys)) {
      message("KOR L132: zero fuel-year profiles use all-industry fallback:")
      print(fallback_keys, n = Inf)
    }
    shares <- shares %>% dplyr::select(state, fuel, year, share)

    # ---- 3. Feedstock-specific allocation shares ---------------------------
    # Newly prepared CSV replaces the SEDS-derived petchem/asphalt profiles.
    feed_share <- get("gcam-usa/gcamkor_industrial_feedstock_share_province")
    require_columns(feed_share, c("province", "fuel", "year", "share"), "Feedstock share")
    feed_share <- feed_share %>% dplyr::transmute(state = as.character(province), fuel,
                                                    year = as.integer(year), share)
    validate_shares <- function(x, fuels, label) {
      check_numeric(x$share, label)
      key <- c("state", "fuel", "year")
      expected <- tidyr::expand_grid(state = provinces, fuel = fuels, year = historical_years)
      if (anyNA(x[key]) || anyDuplicated(x[key]) || nrow(x) != nrow(expected) ||
          nrow(dplyr::anti_join(expected, x, by = key)) ||
          nrow(dplyr::anti_join(x, expected, by = key)) || any(x$share < 0 | x$share > 1)) {
        stop(label, ": invalid/incomplete share panel.", call. = FALSE)
      }
      totals <- x %>% dplyr::group_by(fuel, year) %>%
        dplyr::summarise(value = sum(share), .groups = "drop")
      if (any(abs(totals$value - 1) > tolerance)) stop(label, ": shares must sum to one.")
    }
    validate_shares(shares, energy_fuels, "KOR L132 energy shares")
    validate_shares(feed_share, feed_fuels, "KOR L132 feedstock shares")

    # ---- 4. Allocate national totals and verify conservation ---------------
    # Complete sparse national zero rows; reject unsupported positive fuels or
    # unexpected sectors instead of silently dropping calibrated energy.
    complete_target <- function(x, target_sector, fuels, label) {
      unsupported <- x %>% dplyr::filter(sector != target_sector | !fuel %in% fuels)
      if (any(abs(unsupported$value) > tolerance)) {
        print(unsupported, n = Inf)
        stop(label, ": unsupported nonzero sector or fuel.", call. = FALSE)
      }
      x <- x %>% dplyr::filter(sector == target_sector, fuel %in% fuels)
      grid <- tidyr::expand_grid(sector = target_sector, fuel = fuels, year = historical_years)
      out <- dplyr::left_join(grid, x, by = national_key)
      if (anyNA(out$value)) message(label, ": absent national keys set to structural zero = ", sum(is.na(out$value)))
      out$value <- zero_na(out$value)
      clean_nonnegative(out, label)
    }
    chp_input <- complete_target(chp_input, "chp_elec", chp_fuels, "KOR L132 CHP input")
    chp_output <- complete_target(chp_output, "chp_elec", chp_fuels, "KOR L132 CHP output")
    feedstock <- complete_target(national("L1322.in_EJ_R_indfeed_F_Yh"),
                                 "industry_feedstocks", feed_fuels, "KOR L132 feedstocks")
    coal_feed <- feedstock %>% dplyr::filter(fuel == "coal")
    message("KOR L132: national coal feedstock maximum (EJ) = ", max(coal_feed$value),
            "; 2021 (EJ) = ", coal_feed$value[coal_feed$year == 2021L])
    if (any(coal_feed$value > tolerance)) {
      message("KOR L132: positive coal feedstock allocated with provisional naphtha proxy; review for future refinement.")
    }
    allocate <- function(target, weights, label) {
      x <- weights %>% dplyr::inner_join(target, by = c("fuel", "year")) %>%
        dplyr::transmute(state, sector, fuel, year = as.integer(year), value = value * share) %>%
        dplyr::arrange(state, sector, fuel, year)
      if (nrow(x) != nrow(target) * length(provinces) || anyNA(x) ||
          any(!is.finite(x$value)) || any(x$value < 0) || anyDuplicated(x[regional_key])) {
        stop(label, ": invalid allocated output panel.", call. = FALSE)
      }
      audit <- x %>% dplyr::group_by(sector, fuel, year) %>%
        dplyr::summarise(allocated = sum(value), .groups = "drop") %>%
        dplyr::full_join(target, by = national_key)
      if (anyNA(audit) || nrow(audit) != nrow(target) ||
          any(abs(audit$allocated - audit$value) > tolerance * pmax(1, abs(audit$value)))) {
        stop(label, ": national total not conserved.", call. = FALSE)
      }
      message(label, ": maximum national discrepancy (EJ) = ",
              signif(max(abs(audit$allocated - audit$value)), 8))
      x
    }
    L132.in_EJ_state_indnochp_F <- allocate(nonchp, shares, "KOR L132 non-CHP")
    L132.in_EJ_state_indchp_F <- allocate(chp_input, shares, "KOR L132 CHP input")
    L132.out_EJ_state_indchp_F <- allocate(chp_output, shares, "KOR L132 CHP output")
    L132.in_EJ_state_indfeed_F <- allocate(feedstock, feed_share, "KOR L132 feedstocks")

    message("KOR L132: 2021 national targets (EJ):")
    print(dplyr::bind_rows(dplyr::mutate(nonchp, dataset = "non-CHP"),
                          dplyr::mutate(chp_input, dataset = "CHP input"),
                          dplyr::mutate(chp_output, dataset = "CHP output"),
                          dplyr::mutate(feedstock, dataset = "feedstocks")) %>%
            dplyr::filter(year == 2021L) %>% dplyr::select(dataset, fuel, value), n = Inf)
    message("KOR L132: biomass uses renewables_and_others spatial proxy; refined liquids profile can include feedstocks.")
    message("KOR L132: CHP uses same fuel shares for input and output; check power-sector double counting downstream.")

    # ---- 5. Metadata and legacy outputs ----------------------------------
    general_precursors <- c("energy/mappings/enduse_fuel_aggregation",
                            "energy/mappings/enduse_sector_aggregation",
                            "gcam-usa/states_subregions", "L101.inEIA_EJ_state_S_F",
                            "L122.in_EJ_state_refining_F")
    L132.in_EJ_state_indnochp_F <- L132.in_EJ_state_indnochp_F %>%
      add_title("Korea provincial industrial non-cogeneration energy inputs") %>%
      add_units("EJ") %>%
      add_comments("National no-EFW industry residual: heat fuel inputs added; upstream, CHP, cement and fertilizer deducted; allocated with Korean consumption shares. Biomass uses renewables-and-others proxy; liquids may include feedstock in allocation weights.") %>%
      add_legacy_name("L132.in_EJ_state_indnochp_F") %>%
      add_precursors(general_precursors, "L121.in_EJ_R_unoil_F_Yh",
                     "L122.in_EJ_R_refining_F_Yh", "L122.in_EJ_R_gasproc_F_Yh",
                     "L122.out_EJ_R_gasproc_F_Yh", "L123.in_EJ_R_indchp_F_Yh",
                     "L124.in_EJ_R_heat_F_Yh", "L131.in_EJ_USA_Senduse_F_Yh_noEFW",
                     "L1321.in_EJ_R_cement_F_Y", "L1321.in_EJ_R_indenergy_F_Yh",
                     "L131.share_R_Senduse_heat_Yh", "L1322.in_EJ_R_indenergy_F_Yh")
    L132.in_EJ_state_indchp_F <- L132.in_EJ_state_indchp_F %>%
      add_title("Korea provincial industrial cogeneration energy inputs") %>%
      add_units("EJ") %>%
      add_comments("National CHP inputs allocated using Korean industrial fuel shares (spatial proxy).") %>%
      add_legacy_name("L132.in_EJ_state_indchp_F") %>%
      add_precursors("L123.in_EJ_R_indchp_F_Yh", "L101.inEIA_EJ_state_S_F",
                     "L122.in_EJ_state_refining_F", "gcam-usa/states_subregions")
    L132.out_EJ_state_indchp_F <- L132.out_EJ_state_indchp_F %>%
      add_title("Korea provincial industrial cogeneration electricity outputs") %>%
      add_units("EJ") %>%
      add_comments("National CHP generation allocated using the same Korean industrial fuel shares as CHP inputs.") %>%
      add_legacy_name("L132.out_EJ_state_indchp_F") %>%
      add_precursors("L123.out_EJ_R_indchp_F_Yh", "L101.inEIA_EJ_state_S_F",
                     "L122.in_EJ_state_refining_F", "gcam-usa/states_subregions")
    L132.in_EJ_state_indfeed_F <- L132.in_EJ_state_indfeed_F %>%
      add_title("Korea provincial industrial feedstock inputs") %>%
      add_units("EJ") %>%
      add_comments("National post-fertilizer feedstocks allocated with naphtha/asphalt proxy (liquids) and naphtha proxy (gas and provisional coal).") %>%
      add_legacy_name("L132.in_EJ_state_indfeed_F") %>%
      add_precursors("L1322.in_EJ_R_indfeed_F_Yh", "gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_industrial_feedstock_share_province")
    message("KOR L132: four output tables created; national totals checked.")
    return_data(L132.in_EJ_state_indnochp_F, L132.in_EJ_state_indchp_F,
                L132.out_EJ_state_indchp_F, L132.in_EJ_state_indfeed_F)
  } else {
    stop("Unknown command")
  }
}
