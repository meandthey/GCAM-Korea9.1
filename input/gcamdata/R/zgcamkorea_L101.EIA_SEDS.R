# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea adaptation of zgcamusa_L101.EIA_SEDS.R (GCAM 9.1).
#
# Development-stage data for regional allocation, not a calibrated balance.
# Keep the three legacy output names and state column for downstream chunks.
# Only this replacement (not the original USA producer) should be in R/.
#
# Historical assumption: repeat the earliest available provincial profile
# for earlier historical years and the latest available profile for missing
# later historical years. These are allocation proxies, NOT historical EJ
# estimates. Use national GCAM totals when scaling in downstream chunks.
# Do not invent missing sector/fuel combinations or disaggregate categories.
# Electricity production and fuel input are separate series; do not add them.

#' module_gcamkorea_L101.EIA_SEDS
#' Assemble Korean provincial energy data from preprocessed inputs.
#' @param command API command to execute
#' @param ... other optional parameters
#' @return Declared inputs, outputs, or three legacy L101 tibbles.
module_gcamkorea_L101.EIA_SEDS <- function(command, ...) {
  input_files <- c(
    "gcam-usa/states_subregions",
    "gcam-usa/gcamkor_final_energy_consumption_province",
    "gcam-usa/gcamkor_electricity_generation_province",
    "gcam-usa/gcamkor_electricity_fuel_input_province"
  )

  output_names <- c("L101.EIA_use_all_Bbtu",
                    "L101.inEIA_EJ_state_S_F",
                    "L101.inEIA_EJ_state_S_F_all_years")

  if (command == driver.DECLARE_INPUTS) {
    return(stats::setNames(input_files, rep("FILE", length(input_files))))
  } else if (command == driver.DECLARE_OUTPUTS) {
    return(output_names)
  } else if (command == driver.MAKE) {

    all_data <- list(...)[[1]]
    province <- state <- sector <- fuel <- year <- value <- NULL
    Data_Status <- MSN <- EIA_fuel <- EIA_sector <- NULL

    region_mapping <- get_data(all_data, input_files[1])
    final_energy <- get_data(all_data, input_files[2])
    generation <- get_data(all_data, input_files[3])
    fuel_input <- get_data(all_data, input_files[4])

    if (!"state" %in% names(region_mapping)) {
      stop("states_subregions must contain the legacy state column.")
    }
    provinces <- as.character(region_mapping$state)
    if (length(provinces) != 17L || anyNA(provinces) ||
        any(!nzchar(provinces)) || anyDuplicated(provinces)) {
      stop("states_subregions must contain 17 distinct Korean provinces.")
    }

    # 1. Validate and standardize already-converted EJ data.
    # The source province column is retained internally until output.
    standardize <- function(x, label, sector_name = NULL) {
      cols <- c("province", "fuel", "year", "value")
      if (is.null(sector_name)) cols <- c(cols, "sector")
      if (!all(cols %in% names(x))) {
        stop(label, ": missing columns: ",
             paste(setdiff(cols, names(x)), collapse = ", "))
      }
      if (!is.numeric(x$year) || !is.numeric(x$value) ||
          anyNA(x$year) || anyNA(x$value) ||
          any(!is.finite(x$year)) || any(x$year != floor(x$year)) ||
          any(!is.finite(x$value)) || any(x$value < 0)) {
        stop(label, ": invalid years or energy values.")
      }
      if (!is.null(sector_name)) x$sector <- sector_name
      x <- tibble::tibble(
        province = as.character(x$province),
        sector = as.character(x$sector),
        fuel = as.character(x$fuel),
        year = as.integer(x$year),
        value = as.double(x$value)
      )
      if (!nrow(x) || anyNA(x) ||
          any(!nzchar(x$sector)) || any(!nzchar(x$fuel)) ||
          any(!x$province %in% provinces) ||
          anyDuplicated(x[c("province", "sector", "fuel", "year")])) {
        stop(label, ": empty, invalid or duplicate province-sector-fuel-year data.")
      }
      panel <- x %>%
        dplyr::group_by(sector, fuel, year) %>%
        dplyr::summarise(n = dplyr::n_distinct(province), .groups = "drop")
      if (any(panel$n != length(provinces))) {
        stop(label, ": incomplete provincial panel; do not silently fill missing provinces.")
      }
      x
    }

    final_energy <- standardize(final_energy, "Final energy")
    generation <- standardize(generation, "Generation", "electricity_output")
    fuel_input <- standardize(fuel_input, "Fuel input", "electricity_input")

    # These guards prevent accidental use of the earlier 2025 KEPCO files.
    if (!identical(sort(unique(final_energy$year)), 2011:2024) ||
        !identical(sort(unique(generation$year)), 2021L) ||
        !identical(sort(unique(fuel_input$year)), 2021L)) {
      stop("Expected final energy 2011-2024 and electricity data for 2021 only.")
    }
    if (MODEL_FINAL_BASE_YEAR != 2021L) {
      stop("This development version assumes the GCAM 2021 calibration year.")
    }

    # 2. Keep Korean source categories. Do not split resid_comm into resid
    # and comm, assume public = comm, convert all renewables to biomass,
    # or treat heat as electricity. Subsequent chunks will map them.
    # Generation includes fossil generation as well as renewables.
    # Future L123 must use electricity_input and electricity_output separately.
    # Fuel input covers selected companies only, includes CHP heat, and is
    # not directly comparable to all-plant generation. A reported zero in
    # that table is NOT evidence of zero total provincial fuel consumption.
    observed <- dplyr::bind_rows(
      dplyr::mutate(final_energy, Data_Status = "KOR_SOURCE"),
      dplyr::mutate(generation, Data_Status = "KOR_SOURCE"),
      dplyr::mutate(fuel_input, Data_Status = "KOR_PARTIAL_COVERAGE")
    )
    if (anyDuplicated(observed[c("province", "sector", "fuel", "year")])) {
      stop("Overlapping source keys in the Korean energy data.")
    }

    # 3. Fill only missing historical YEAR profiles, not missing fuels.
    # Copy an entire provincial vector to keep its regional shares intact.
    # For an interior missing year use the nearest earlier profile;
    # before the first observation use the first profile.
    # Final energy: 1971-2010 -> 2011 profile.
    # Electricity: 1971-2020 -> 2021 profile.
    # No forward projection of electricity beyond 2021 is made.
    extend_profile <- function(x) {
      available_years <- sort(unique(x$year))
      missing_years <- setdiff(HISTORICAL_YEARS, available_years)
      if (!length(missing_years)) return(x)
      copies <- lapply(missing_years, function(target_year) {
        earlier <- available_years[available_years <= target_year]
        anchor <- if (length(earlier)) max(earlier) else min(available_years)
        out <- x[x$year == anchor, , drop = FALSE]
        out$year <- as.integer(target_year)
        out$Data_Status <- paste0(out$Data_Status, "_PROXY_", anchor)
        out
      })
      dplyr::bind_rows(x, dplyr::bind_rows(copies))
    }

    profiles <- split(observed, list(observed$sector, observed$fuel), drop = TRUE)
    all_years <- dplyr::bind_rows(lapply(profiles, extend_profile)) %>%
      dplyr::arrange(province, sector, fuel, year)

    if (anyNA(all_years) ||
        anyDuplicated(all_years[c("province", "sector", "fuel", "year")])) {
      stop("Invalid extended province-sector-fuel-year data.")
    }

    historical <- all_years %>% dplyr::filter(year %in% HISTORICAL_YEARS)
    check <- historical %>%
      dplyr::group_by(sector, fuel) %>%
      dplyr::summarise(n = dplyr::n(), .groups = "drop")
    if (any(check$n != length(provinces) * length(HISTORICAL_YEARS))) {
      stop("Incomplete historical provincial profiles.")
    }

    # 4. Produce the two EJ outputs with the original names and schema.
    # All input values already in EJ; no EIA HHV-to-LHV factor is applied.
    legacy_ej <- function(x) {
      x %>%
        dplyr::transmute(state = province, sector, fuel, year, value) %>%
        dplyr::arrange(fuel, sector, state, year)
    }
    L101.inEIA_EJ_state_S_F <- legacy_ej(historical)
    L101.inEIA_EJ_state_S_F_all_years <- legacy_ej(all_years)

    # 5. Legacy Bbtu table (schema compatibility only).
    # CONV_BTU_KJ is the GCAM physical conversion constant.
    # 1 billion Btu = CONV_BTU_KJ * 1e-6 EJ.
    # This is only a unit conversion, NOT a calorific-basis adjustment.
    # EIA-specific labels are deliberately synthetic, so they cannot be
    # mistaken for observed EIA petroleum-product / transport mode codes.
    # The downstream USA L154 transport chunk MUST be adapted.
    ej_per_bbtu <- CONV_BTU_KJ * 1e-6
    L101.EIA_use_all_Bbtu <- all_years %>%
      dplyr::transmute(
        Data_Status,
        state = province,
        MSN = paste("KOR", sector, fuel, sep = "__"),
        year,
        value = value / ej_per_bbtu,
        EIA_fuel = paste0("KOR_", fuel),
        EIA_sector = paste0("KOR_", sector),
        sector,
        fuel
      ) %>%
      dplyr::arrange(Data_Status, state, MSN, EIA_fuel,
                     EIA_sector, sector, fuel, dplyr::desc(year))

    # Audit: the compatibility table must round-trip to the EJ values.
    roundtrip <- L101.EIA_use_all_Bbtu %>%
      dplyr::transmute(state, sector, fuel, year, value = value * ej_per_bbtu) %>%
      dplyr::arrange(fuel, sector, state, year)
    if (!isTRUE(all.equal(roundtrip, L101.inEIA_EJ_state_S_F_all_years,
                          tolerance = 1e-10, check.attributes = FALSE))) {
      stop("EJ/Bbtu round-trip validation failed.")
    }

    notes <- paste(
      "Published Korean final energy 2011-2024 (2024 provisional);",
      "2021 generation and partial thermal fuel input on source calorific basis.",
      "Missing historical years use copied provincial profiles for allocation only;",
      "they are not observed historical energy or calibrated national totals.",
      "Early Sejong structural zeros are retained. Heat and mixed renewables retained.",
      "Fossil generation and fuel consumption are separate; do not sum.",
      "Building, refining, feedstock, transport and electricity modules require adaptation."
    )

    L101.EIA_use_all_Bbtu <- L101.EIA_use_all_Bbtu %>%
      add_title("Korea provincial energy data (legacy SEDS-compatible schema)") %>%
      add_units("Billion BTU") %>%
      add_comments(paste(notes, "Synthetic KOR codes; not genuine EIA MSN or product codes.",
                         "Proxy and partial-coverage rows identified in Data_Status.")) %>%
      add_legacy_name("L101.EIA_use_all_Bbtu") %>%
      add_precursors(input_files[1], input_files[2], input_files[3], input_files[4])

    L101.inEIA_EJ_state_S_F <- L101.inEIA_EJ_state_S_F %>%
      add_title("Korea provincial energy data and historical allocation profiles") %>%
      add_units("EJ") %>%
      add_comments(notes) %>%
      add_legacy_name("L101.inEIA_EJ_state_S_F") %>%
      add_precursors(input_files[1], input_files[2], input_files[3], input_files[4])

    L101.inEIA_EJ_state_S_F_all_years <- L101.inEIA_EJ_state_S_F_all_years %>%
      add_title("Korea provincial energy data and allocation profiles, all available years") %>%
      add_units("EJ") %>%
      add_comments(notes) %>%
      add_precursors(input_files[1], input_files[2], input_files[3], input_files[4])

    message("KOR L101: source profiles and historical allocation proxies by status:")
    print(dplyr::count(all_years, Data_Status))
    message("KOR L101: fuel input is partial coverage; downstream L122/L123/L132/L142/L154 ",
            "and emissions chunks require Korea-specific adaptation.")

    return_data(L101.EIA_use_all_Bbtu,
                L101.inEIA_EJ_state_S_F,
                L101.inEIA_EJ_state_S_F_all_years)
  } else {
    stop("Unknown command")
  }
}
