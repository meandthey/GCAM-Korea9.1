# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea 9.1 adaptation of zgcamusa_L122.Refining.R.
# Replace (do not run alongside) the original USA chunk in R/.
#
# Allocate GCAM national historical oil refining and biodiesel energy
# inputs/outputs to Korean provinces. Preserve national totals and the
# legacy output names and column schema for downstream GCAM-USA chunks.
# Oil: annual refinery capacity shares (1971-1992 use 1993 shares).
# Biodiesel: fixed 2021 newly reported capacity shares (spatial proxy), NOT actual plant locations.
# Unsupported historical sectors (corn ethanol, gtl, ctl, etc.) may be
# omitted ONLY if all their national input and output values are zero.
# Future sector/technology structure is not changed by this Level 1 chunk.

#' module_gcamkorea_L122.refining
#' Allocate national refinery input and output to Korean provinces.
#' @param command API command to execute.
#' @param ... Other optional parameters.
#' @return Declared inputs/outputs or two legacy L122 tibbles.
module_gcamkorea_L122.refining <- function(command, ...) {

  if (command == driver.DECLARE_INPUTS) {
    return(c("L122.in_EJ_R_refining_F_Yh",
             "L122.out_EJ_R_refining_F_Yh",
             FILE = "gcam-usa/states_subregions",
             FILE = "gcam-usa/gcamkor_oil_refining_share_province",
             FILE = "gcam-usa/gcamkor_biodiesel_share_province"))
  } else if (command == driver.DECLARE_OUTPUTS) {
    return(c("L122.in_EJ_state_refining_F",
             "L122.out_EJ_state_refining_F"))
  } else if (command == driver.MAKE) {

    all_data <- list(...)[[1]]
    province <- state <- sector <- fuel <- year <- value <- share <- NULL

    if (!exists("gcamkorea.KOR_CODE", inherits = TRUE)) {
      stop("Define gcamkorea.KOR_CODE in constants.R.", call. = FALSE)
    }
    stopifnot(length(gcamkorea.KOR_CODE) == 1L, gcamkorea.KOR_CODE == 28)

    historical_years <- as.integer(HISTORICAL_YEARS)
    if (!identical(historical_years, 1971:2021)) {
      stop("The refinery shares in this version are prepared for 1971-2021.",
           call. = FALSE)
    }
    tolerance <- 1e-10
    supported_sectors <- c("oil refining", "biodiesel")

    # ---- 1. Read the declared national energy and provincial share inputs ----

    national_input_raw <- get_data(all_data, "L122.in_EJ_R_refining_F_Yh")
    national_output_raw <- get_data(all_data, "L122.out_EJ_R_refining_F_Yh")
    states_subregions <- get_data(all_data, "gcam-usa/states_subregions")
    oil_share_raw <- get_data(all_data, "gcam-usa/gcamkor_oil_refining_share_province")
    biodiesel_share_raw <- get_data(all_data, "gcam-usa/gcamkor_biodiesel_share_province")

    if (!"state" %in% names(states_subregions)) {
      stop("states_subregions must include the legacy state column.", call. = FALSE)
    }
    provinces <- as.character(states_subregions$state)
    if (length(provinces) != 17L || anyNA(provinces) ||
        any(!nzchar(provinces)) || anyDuplicated(provinces)) {
      stop("Expected 17 distinct Korean province codes.", call. = FALSE)
    }

    # National energy values (EJ) come directly from the existing GCAM chunk.
    # Reject missing/nonfinite values and duplicate keys. Any signed
    # net-energy flows are preserved (not clipped), with a diagnostic.
    validate_national <- function(x, label) {
      required <- c("GCAM_region_ID", "sector", "fuel", "year", "value")
      if (!all(required %in% names(x))) {
        stop(label, ": missing columns.", call. = FALSE)
      }
      x <- as.data.frame(x[required], stringsAsFactors = FALSE)
      x <- x[!is.na(x$GCAM_region_ID) &
               x$GCAM_region_ID == gcamkorea.KOR_CODE &
               x$year %in% historical_years,
             c("sector", "fuel", "year", "value"), drop = FALSE]
      if (!nrow(x) || anyNA(x) || !is.numeric(x$value) ||
          any(!is.finite(x$value)) || !is.numeric(x$year) ||
          any(x$year != floor(x$year)) ||
          any(!nzchar(as.character(x$sector))) ||
          any(!nzchar(as.character(x$fuel))) ||
          anyDuplicated(x[c("sector", "fuel", "year")])) {
        stop(label, ": invalid or duplicate national energy rows.", call. = FALSE)
      }
      x$sector <- as.character(x$sector)
      x$fuel <- as.character(x$fuel)
      x$year <- as.integer(x$year)
      x$value <- as.double(x$value)

      # Do not silently drop any nonzero national sectors without shares.
      omitted <- x[!x$sector %in% supported_sectors, , drop = FALSE]
      if (any(abs(omitted$value) > tolerance)) {
        stop(label, ": nonzero historical data for unallocated sectors: ",
             paste(unique(omitted$sector[abs(omitted$value) > tolerance]),
                   collapse = ", "), call. = FALSE)
      }
      if (nrow(omitted)) {
        message(label, ": zero historical sectors omitted: ",
                paste(unique(omitted$sector), collapse = ", "))
      }

      x <- x[x$sector %in% supported_sectors, , drop = FALSE]
      if (!setequal(unique(x$sector), supported_sectors)) {
        stop(label, ": missing oil refining or biodiesel.", call. = FALSE)
      }
      # Each national sector-fuel series should cover all historical years,
      # including zero years. No missing-year values are fabricated here.
      counts <- aggregate(year ~ sector + fuel, x, FUN = length)
      if (any(counts$year != length(historical_years))) {
        stop(label, ": incomplete national historical fuel series.", call. = FALSE)
      }
      if (any(x$value < -tolerance)) {
        message(label, ": negative national net flows retained; inspect source.")
      }
      x
    }

    national_input <- validate_national(national_input_raw, "KOR L122 input")
    national_output <- validate_national(national_output_raw, "KOR L122 output")

    # ---- 2. Validate provincial share data ----------------------------------

    validate_share <- function(x, sector_name) {
      required <- c("province", "year", "share")
      if (!all(required %in% names(x))) {
        stop(sector_name, ": missing province/year/share.", call. = FALSE)
      }
      x <- as.data.frame(x[required], stringsAsFactors = FALSE)
      if (!is.numeric(x$year) || !is.numeric(x$share) || anyNA(x) ||
          any(!is.finite(x$year)) || any(x$year != floor(x$year)) ||
          any(!is.finite(x$share)) || any(x$share < 0 | x$share > 1) ||
          anyDuplicated(x[c("province", "year")])) {
        stop(sector_name, ": invalid or duplicate share rows.", call. = FALSE)
      }
      # Oil file also contains 2022-2025 observations. Do not use them
      # for the 1971-2021 historical calibration.
      x <- x[x$year %in% historical_years, , drop = FALSE]
      x$province <- as.character(x$province)
      x$year <- as.integer(x$year)
      if (nrow(x) != length(provinces) * length(historical_years) ||
          !setequal(x$province, provinces) ||
          !setequal(x$year, historical_years) ||
          any(table(x$year) != length(provinces))) {
        stop(sector_name, ": incomplete province/year share panel.", call. = FALSE)
      }
      sums <- aggregate(share ~ year, x, FUN = sum)
      if (any(abs(sums$share - 1) > tolerance)) {
        stop(sector_name, ": annual province shares do not sum to one.",
             call. = FALSE)
      }
      x$sector <- sector_name
      x[c("province", "sector", "year", "share")]
    }

    oil_shares <- validate_share(oil_share_raw, "oil refining")
    biodiesel_shares <- validate_share(biodiesel_share_raw, "biodiesel")
    shares <- rbind(oil_shares, biodiesel_shares)

    # ---- 3. Multiply national flows by the shares --------------------------
    # For each national sector-fuel-year row, replicate to all 17 provinces.
    # The many-to-many join on sector/year is deliberate: each national
    # fuel gets every province's share. Base merge avoids join warnings.

    allocate <- function(national, label) {
      regional <- merge(national, shares, by = c("sector", "year"),
                        all.x = TRUE, sort = FALSE)
      if (nrow(regional) != nrow(national) * length(provinces) ||
          anyNA(regional$province) || anyNA(regional$share)) {
        stop(label, ": missing or duplicated share matches.", call. = FALSE)
      }
      result <- tibble::tibble(
        state = regional$province,  # legacy downstream interface
        sector = regional$sector,
        fuel = regional$fuel,
        year = as.integer(regional$year),
        value = as.double(regional$value * regional$share)
      )
      if (anyNA(result) || any(!is.finite(result$value)) ||
          anyDuplicated(result[c("state", "sector", "fuel", "year")])) {
        stop(label, ": invalid allocated data.", call. = FALSE)
      }

      # Check national conservation independently by sector, fuel and year.
      check <- aggregate(value ~ sector + fuel + year, result, sum)
      names(check)[names(check) == "value"] <- "allocated"
      check <- merge(national, check, by = c("sector", "fuel", "year"),
                     all = TRUE, sort = FALSE)
      if (nrow(check) != nrow(national) || anyNA(check) ||
          any(abs(check$allocated - check$value) >
                tolerance * pmax(1, abs(check$value)))) {
        stop(label, ": allocated values do not reproduce national totals.",
             call. = FALSE)
      }
      message(label, ": maximum national discrepancy (EJ) = ",
              signif(max(abs(check$allocated - check$value)), 8))

      result %>% dplyr::arrange(sector, fuel, state, year)
    }

    L122.in_EJ_state_refining_F <- allocate(national_input, "KOR L122 input")
    L122.out_EJ_state_refining_F <- allocate(national_output, "KOR L122 output")

    # National L122 labels refinery output "oil", while the original USA
    # L122 selects fuel.x from its crude-oil allocation table ("crude oil").
    # Keep the legacy label on the OUTPUT ONLY for compatibility.
    # It denotes oil refining production, NOT extraction of crude oil.
    # Conservation was checked using the original national fuel key above.
    if (!setequal(unique(national_output$fuel[
                        national_output$sector == "oil refining"]), "oil") ||
        !setequal(unique(national_output$fuel[
                        national_output$sector == "biodiesel"]), "biomass oil")) {
      stop("Unexpected national refinery output fuel labels.", call. = FALSE)
    }
    L122.out_EJ_state_refining_F <- L122.out_EJ_state_refining_F %>%
      dplyr::mutate(fuel = ifelse(sector == "oil refining", "crude oil", fuel))

    # ---- 4. Attach metadata and return the two legacy output tables ---------

    notes <- paste(
      "Korean national GCAM flows allocated by provincial shares;",
      "oil refining uses annual refinery capacity shares, with 1993 proxy for 1971-1992;",
      "biodiesel uses fixed 2021 newly reported capacity shares as a spatial proxy, not physical facility locations.",
      "Both inputs and outputs use the same sector-year shares.",
      "National conservation checked by sector, fuel and year.",
      "Historical sectors without shares omitted only after zero-flow checks."
    )

    L122.in_EJ_state_refining_F <- L122.in_EJ_state_refining_F %>%
      add_title("Refinery energy inputs by Korean province, sector and fuel") %>%
      add_units("EJ") %>%
      add_comments(notes) %>%
      add_legacy_name("L122.in_EJ_state_refining_F") %>%
      add_precursors("L122.in_EJ_R_refining_F_Yh",
                     "gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_oil_refining_share_province",
                     "gcam-usa/gcamkor_biodiesel_share_province")

    L122.out_EJ_state_refining_F <- L122.out_EJ_state_refining_F %>%
      add_title("Refinery output by Korean province and sector") %>%
      add_units("EJ") %>%
      add_comments(paste(notes, "Legacy oil refining output fuel='crude oil' denotes refined production.")) %>%
      add_legacy_name("L122.out_EJ_state_refining_F") %>%
      add_precursors("L122.out_EJ_R_refining_F_Yh",
                     "gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_oil_refining_share_province",
                     "gcam-usa/gcamkor_biodiesel_share_province")

    message("KOR L122: provincial output totals for the 2021 calibration year (EJ):")
    print(L122.out_EJ_state_refining_F %>%
            dplyr::filter(year == 2021L) %>%
            dplyr::group_by(sector) %>%
            dplyr::summarise(value = sum(value), .groups = "drop"))
    message("KOR L122: input rows = ", nrow(L122.in_EJ_state_refining_F),
            "; output rows = ", nrow(L122.out_EJ_state_refining_F))

    return_data(L122.in_EJ_state_refining_F, L122.out_EJ_state_refining_F)

  } else {
    stop("Unknown command")
  }
}
