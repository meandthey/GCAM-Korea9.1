# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea 9.1 adaptation of zgcamusa_L131.enduse_noEFW.R.
# Replace the original USA chunk (do not run both chunks).
# Preserve the legacy output names and five-column data schema for L132,
# L142 and L154. No new CSV files are required.
#
# This chunk balances national end-use electricity against electricity
# delivered by the T&D sector, after deducting upstream refining/unoil use.
# Use the Original GCAM L1011 energy balance before energy-for-water (EFW)
# deductions, as in GCAM-USA. Avoid double counting national EFW in later
# Korea module/configuration development.
#
# Heat is NOT modeled as an independent Korean supply/final-use fuel.
# Keep intermediate heat observations here (do not zero them); downstream
# L132/L142 will allocate the primary fuel inputs of L124 heat production
# using Original GCAM L131 heat shares, following the USA no-district-heat
# approach. No change to A_regions or the global L131 module here.
#
#' module_gcamkorea_L131.enduse_noEFW
#' Prepare Korea historical final energy consumption before EFW deductions.
#' @param command Data system API command.
#' @param ... Additional arguments.
#' @return Input/output declarations or two legacy L131 tibbles.
module_gcamkorea_L131.enduse_noEFW <- function(command, ...) {
  if (command == driver.DECLARE_INPUTS) {
    return(c(FILE = "energy/mappings/enduse_sector_aggregation",
             "L1011.en_bal_EJ_R_Si_Fi_Yh",
             "L121.in_EJ_R_unoil_F_Yh",
             "L122.in_EJ_R_refining_F_Yh",
             "L126.out_EJ_R_electd_F_Yh"))
  } else if (command == driver.DECLARE_OUTPUTS) {
    return(c("L131.in_EJ_USA_Senduse_F_Yh_noEFW",
             "L131.in_EJ_USA_Senduse_F_Yh_noEFW_bldAdj"))
  } else if (command == driver.MAKE) {

    all_data <- list(...)[[1]]
    GCAM_region_ID <- sector <- fuel <- year <- value <- NULL

    if (!exists("gcamkorea.KOR_CODE", inherits = TRUE)) {
      stop("Define gcamkorea.KOR_CODE <- 28 in constants.R.", call. = FALSE)
    }
    stopifnot(length(gcamkorea.KOR_CODE) == 1L, gcamkorea.KOR_CODE == 28)
    historical_years <- as.integer(HISTORICAL_YEARS)
    stopifnot(length(historical_years) > 0L, !anyNA(historical_years),
              !anyDuplicated(historical_years))
    tolerance <- 1e-10

    # ---- 1. Read original national inputs ---------------------------------
    enduse_sector_aggregation <- get_data(all_data, "energy/mappings/enduse_sector_aggregation")
    energy_balance <- get_data(all_data, "L1011.en_bal_EJ_R_Si_Fi_Yh", strip_attributes = TRUE)
    unoil <- get_data(all_data, "L121.in_EJ_R_unoil_F_Yh", strip_attributes = TRUE)
    refining <- get_data(all_data, "L122.in_EJ_R_refining_F_Yh", strip_attributes = TRUE)
    electd <- get_data(all_data, "L126.out_EJ_R_electd_F_Yh", strip_attributes = TRUE)

    output_cols <- c("GCAM_region_ID", "sector", "fuel", "year", "value")
    key_cols <- c("GCAM_region_ID", "sector", "fuel", "year")

    if (!"sector" %in% names(enduse_sector_aggregation)) {
      stop("enduse_sector_aggregation must include sector.", call. = FALSE)
    }
    enduse_sectors <- unique(as.character(enduse_sector_aggregation$sector))
    stopifnot(length(enduse_sectors) > 0L, !anyNA(enduse_sectors))

    # Validate the selected Korean data, not unrelated foreign regions.
    get_kor_history <- function(x, label, with_sector = TRUE) {
      required <- if (with_sector) output_cols else
        c("GCAM_region_ID", "fuel", "year", "value")
      if (is.null(x) || !all(required %in% names(x))) {
        stop(label, ": missing required input columns.", call. = FALSE)
      }
      x <- x %>%
        dplyr::ungroup() %>%
        dplyr::filter(GCAM_region_ID == gcamkorea.KOR_CODE,
                      year %in% historical_years) %>%
        dplyr::select(dplyr::all_of(required))
      if (anyNA(x) || !is.numeric(x$value) || any(!is.finite(x$value))) {
        stop(label, ": NA or nonfinite Korean energy data.", call. = FALSE)
      }
      x
    }

    enduse <- get_kor_history(energy_balance, "KOR L1011") %>%
      dplyr::filter(sector %in% enduse_sectors)
    if (!nrow(enduse) || anyDuplicated(enduse[key_cols])) {
      stop("KOR L131: missing or duplicate end-use energy balance keys.", call. = FALSE)
    }
    if (any(enduse$value < -tolerance)) {
      message("KOR L131: signed net energy flows retained from original energy balance.")
    }

    # ---- 2. Electricity supply and upstream deductions --------------------
    # L121 can be sparse or contain no Korean electricity rows. Absence
    # of a specific upstream electricity flow is treated as zero, not as
    # missing electricity supply. Aggregate by year only after filtering
    # to Korea and electricity. A supplied NA is an error (not set to zero).
    upstream_by_year <- function(x, label) {
      rows <- get_kor_history(x, label, with_sector = FALSE)
      rows %>%
        dplyr::filter(fuel == "electricity") %>%
        dplyr::group_by(year) %>%
        dplyr::summarise(value = sum(value), .groups = "drop")
    }
    unoil_elect <- upstream_by_year(unoil, "KOR L121")
    refining_elect <- upstream_by_year(refining, "KOR L122")
    # The historical national refining module is expected to have all years.
    # If an upstream flow has sparse annual coverage with nonzero values,
    # report the assumption rather than silently filling years.
    for (u in list(unoil_elect, refining_elect)) {
      if (nrow(u) && any(abs(u$value) > tolerance) &&
          !setequal(u$year, historical_years)) {
        message("KOR L131: sparse upstream electricity series; missing years treated as zero.")
      }
    }

    delivered <- get_kor_history(electd, "KOR L126") %>%
      dplyr::filter(fuel == "electricity") %>%
      dplyr::select(year, value)
    if (anyDuplicated(delivered$year) ||
        !setequal(delivered$year, historical_years) ||
        any(delivered$value < -tolerance)) {
      stop("KOR L131: invalid or incomplete annual delivered electricity in L126.",
           call. = FALSE)
    }

    unscaled_elect <- enduse %>%
      dplyr::filter(fuel == "electricity") %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(unscaled = sum(value), .groups = "drop")
    if (!setequal(unscaled_elect$year, historical_years)) {
      stop("KOR L131: incomplete historical end-use electricity series.", call. = FALSE)
    }

    electricity_audit <- tibble::tibble(year = historical_years) %>%
      dplyr::left_join(dplyr::rename(delivered, delivered = value), by = "year") %>%
      dplyr::left_join(dplyr::rename(unoil_elect, unoil = value), by = "year") %>%
      dplyr::left_join(dplyr::rename(refining_elect, refining = value), by = "year") %>%
      dplyr::left_join(unscaled_elect, by = "year") %>%
      tidyr::replace_na(list(unoil = 0, refining = 0)) %>%
      dplyr::mutate(target = delivered - unoil - refining)

    if (anyNA(electricity_audit) ||
        any(!is.finite(electricity_audit$target)) ||
        any(electricity_audit$target < -tolerance) ||
        any(electricity_audit$unscaled < -tolerance)) {
      stop("KOR L131: invalid national electricity balance; inspect L1011/L121/L122/L126.",
           call. = FALSE)
    }

    # A zero denominator is allowed only if the target is also zero.
    # Preserve the original sector pattern (factor 1) in that case.
    zero_denominator <- abs(electricity_audit$unscaled) <= tolerance
    electricity_audit$target[abs(electricity_audit$target) <= tolerance] <- 0
    if (any(zero_denominator & abs(electricity_audit$target) > tolerance)) {
      stop("KOR L131: positive available electricity but zero end-use denominator.",
           call. = FALSE)
    }
    electricity_audit$scaler <- rep(1, nrow(electricity_audit))
    electricity_audit$scaler[!zero_denominator] <-
      electricity_audit$target[!zero_denominator] /
      electricity_audit$unscaled[!zero_denominator]
    stopifnot(all(is.finite(electricity_audit$scaler)), all(electricity_audit$scaler >= 0))

    # ---- 3. Rebalance electricity, preserve other fuels -------------------
    # Keep explicit heat observations in this INTERMEDIATE table only.
    # The downstream no-heat pathway uses them to account for heat inputs;
    # do not drop or reallocate here (that would double count or lose energy).
    enduse_scaled <- enduse %>%
      dplyr::left_join(dplyr::select(electricity_audit, year, scaler), by = "year") %>%
      dplyr::mutate(value = dplyr::if_else(fuel == "electricity", value * scaler, value)) %>%
      dplyr::select(dplyr::all_of(output_cols)) %>%
      dplyr::arrange(sector, fuel, year)

    stopifnot(nrow(enduse_scaled) == nrow(enduse),
              !anyNA(enduse_scaled), all(is.finite(enduse_scaled$value)),
              !anyDuplicated(enduse_scaled[key_cols]))

    scaled_totals <- enduse_scaled %>%
      dplyr::filter(fuel == "electricity") %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(scaled = sum(value), .groups = "drop")
    electricity_audit <- electricity_audit %>%
      dplyr::left_join(scaled_totals, by = "year") %>%
      dplyr::mutate(discrepancy = scaled - target)
    stopifnot(!anyNA(electricity_audit),
              all(abs(electricity_audit$discrepancy) <=
                    tolerance * pmax(1, abs(electricity_audit$target))))

    # Verify every non-electricity observation, including heat, is unchanged.
    non_electric <- function(x) {
      x %>% dplyr::filter(fuel != "electricity") %>%
        dplyr::arrange(GCAM_region_ID, sector, fuel, year)
    }
    stopifnot(isTRUE(all.equal(as.data.frame(non_electric(enduse)),
                               as.data.frame(non_electric(enduse_scaled)),
                               tolerance = 0, check.attributes = FALSE)))

    # ---- 4. GCAM-USA building biomass remapping --------------------------
    # The second output contains buildings only, not all final energy uses.
    # Transfer residential traditional biomass to regular biomass. Unlike
    # the original code, explicitly create a biomass row if none exists.
    # Keep biomass_tradbio rows (where present) with zero after remapping.
    buildings <- enduse_scaled %>% dplyr::filter(grepl("bld", sector))
    if (!nrow(buildings)) {
      stop("KOR L131: no building sector rows found.", call. = FALSE)
    }
    residential_bio <- buildings %>%
      dplyr::filter(grepl("resid", sector), fuel %in% c("biomass", "biomass_tradbio"))
    bio_combined <- residential_bio %>%
      dplyr::group_by(GCAM_region_ID, sector, year) %>%
      dplyr::summarise(value = sum(value), .groups = "drop") %>%
      dplyr::mutate(fuel = "biomass") %>%
      dplyr::select(dplyr::all_of(output_cols))
    bio_trad_zero <- residential_bio %>%
      dplyr::filter(fuel == "biomass_tradbio") %>%
      dplyr::mutate(value = 0)
    buildings_adjusted <- buildings %>%
      dplyr::anti_join(residential_bio, by = key_cols) %>%
      dplyr::bind_rows(bio_combined, bio_trad_zero) %>%
      dplyr::select(dplyr::all_of(output_cols)) %>%
      dplyr::arrange(sector, fuel, year)

    stopifnot(!anyNA(buildings_adjusted), all(is.finite(buildings_adjusted$value)),
              !anyDuplicated(buildings_adjusted[key_cols]))
    bld_totals <- function(x, col) {
      x %>% dplyr::group_by(GCAM_region_ID, sector, year) %>%
        dplyr::summarise(value = sum(value), .groups = "drop") %>%
        dplyr::rename(!!col := value)
    }
    bld_check <- dplyr::full_join(bld_totals(buildings, "before"),
                                 bld_totals(buildings_adjusted, "after"),
                                 by = c("GCAM_region_ID", "sector", "year"))
    stopifnot(!anyNA(bld_check),
              all(abs(bld_check$after - bld_check$before) <=
                    tolerance * pmax(1, abs(bld_check$before))))
    stopifnot(all(buildings_adjusted$value[
      grepl("resid", buildings_adjusted$sector) &
        buildings_adjusted$fuel == "biomass_tradbio"] == 0))

    # ---- 5. Diagnostics and legacy outputs --------------------------------
    message("KOR L131: 2021 electricity balance (EJ; scaler is unitless):")
    print(electricity_audit %>%
            dplyr::filter(year == MODEL_FINAL_BASE_YEAR), width = Inf)
    message("KOR L131: electricity maximum annual discrepancy (EJ) = ",
            signif(max(abs(electricity_audit$discrepancy)), 8))
    message("KOR L131: electricity scaler range = ",
            paste(signif(range(electricity_audit$scaler), 8), collapse = " to "))
    message("KOR L131: building biomass maximum conservation discrepancy (EJ) = ",
            signif(max(abs(bld_check$after - bld_check$before)), 8))
    message("KOR L131: original heat observations retained in intermediate data; ",
            "no independent heat sector is created by this chunk.")
    message("KOR L131: two outputs; final energy rows = ", nrow(enduse_scaled),
            "; building rows = ", nrow(buildings_adjusted))

    L131.in_EJ_USA_Senduse_F_Yh_noEFW <- enduse_scaled %>%
      add_title("Final scaled energy input for South Korea / end-use sector (incl CHP) / fuel / historical year (no EFW)") %>%
      add_units("EJ") %>%
      add_comments("Korean Original GCAM L1011 energy balance adjusted to delivered electricity minus upstream inputs; EFW not separately deducted.") %>%
      add_comments("Heat observations retained at this intermediate stage for subsequent no-independent-heat fuel allocation.") %>%
      add_precursors("energy/mappings/enduse_sector_aggregation",
                     "L1011.en_bal_EJ_R_Si_Fi_Yh", "L121.in_EJ_R_unoil_F_Yh",
                     "L122.in_EJ_R_refining_F_Yh", "L126.out_EJ_R_electd_F_Yh")

    L131.in_EJ_USA_Senduse_F_Yh_noEFW_bldAdj <- buildings_adjusted %>%
      add_title("Final scaled building energy input for South Korea / building sector / fuel / historical year (no EFW)") %>%
      add_units("EJ") %>%
      add_comments("Buildings only; residential traditional biomass merged into biomass, conserving energy by sector and year; original heat retained for downstream allocation.") %>%
      add_precursors("energy/mappings/enduse_sector_aggregation",
                     "L1011.en_bal_EJ_R_Si_Fi_Yh", "L121.in_EJ_R_unoil_F_Yh",
                     "L122.in_EJ_R_refining_F_Yh", "L126.out_EJ_R_electd_F_Yh")

    return_data(L131.in_EJ_USA_Senduse_F_Yh_noEFW,
                L131.in_EJ_USA_Senduse_F_Yh_noEFW_bldAdj)
  } else {
    stop("Unknown command")
  }
}
