# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea 9.1 adaptation of zgcamusa_L1321.cement.R.
# Replace the USA chunk; do not run both (identical legacy output names).
#
# National cement production and fuel inputs are allocated with provincial
# C23 shipment shares, following the GCAM-Korea 5.3 spatial proxy.
# National IO coefficients are copied unchanged, NOT multiplied by shares.
# The source profile is held constant across 1971-2021; it is not a
# measurement of actual provincial cement production or facility location.
# Process heat is an internal cement technology input, not district heat.
# National cement accounting (including upstream adjustments) is unchanged.

#' module_gcamkorea_L1321.cement
#' Allocate historical Korean cement production and energy inputs to provinces.
#' @param command Data system API command.
#' @param ... Other optional parameters.
#' @return Declared inputs/outputs or three legacy L1321 tibbles.
module_gcamkorea_L1321.cement <- function(command, ...) {
  input_names <- c(FILE = "gcam-usa/states_subregions",
                   FILE = "gcam-usa/gcamkor_cement_share_province",
                   "L1321.out_Mt_R_cement_Yh",
                   "L1321.IO_GJkg_R_cement_F_Yh",
                   "L1321.in_EJ_R_cement_F_Y")
  output_names <- c("L1321.out_Mt_state_cement_Yh",
                    "L1321.IO_GJkg_state_cement_F_Yh",
                    "L1321.in_EJ_state_cement_F_Y")
  if (command == driver.DECLARE_INPUTS) {
    return(input_names)
  } else if (command == driver.DECLARE_OUTPUTS) {
    return(output_names)
  } else if (command == driver.MAKE) {
    all_data <- list(...)[[1]]
    state <- sector <- fuel <- year <- value <- NULL

    if (!exists("gcamkorea.KOR_CODE", inherits = TRUE)) {
      stop("Define gcamkorea.KOR_CODE in constants.R.", call. = FALSE)
    }
    stopifnot(length(gcamkorea.KOR_CODE) == 1L, gcamkorea.KOR_CODE == 28)
    historical_years <- as.integer(HISTORICAL_YEARS)
    stopifnot(identical(historical_years, 1971:2021))
    tolerance <- 1e-10

    get <- function(name) get_data(all_data, name, strip_attributes = TRUE)
    require_columns <- function(x, cols, label) {
      absent <- setdiff(cols, names(x))
      if (length(absent)) {
        stop(label, ": missing columns: ", paste(absent, collapse = ", "),
             call. = FALSE)
      }
    }

    # ---- 1. Validate the provincial allocation data -----------------------
    states_subregions <- get("gcam-usa/states_subregions")
    require_columns(states_subregions, "state", "states_subregions")
    provinces <- as.character(states_subregions$state)
    if (length(provinces) != 17L || anyNA(provinces) ||
        any(!nzchar(provinces)) || anyDuplicated(provinces)) {
      stop("KOR L1321: expected 17 distinct Korean provinces.", call. = FALSE)
    }

    shares <- get("gcam-usa/gcamkor_cement_share_province")
    require_columns(shares, c("province", "year", "share"), "Cement shares")
    shares <- as.data.frame(shares[c("province", "year", "share")])
    names(shares)[1L] <- "state" # Legacy downstream schema
    shares$state <- as.character(shares$state)
    if (anyNA(shares) || !is.numeric(shares$year) ||
        !is.numeric(shares$share) || any(!is.finite(shares$share)) ||
        any(shares$share < 0 | shares$share > 1) ||
        anyDuplicated(shares[c("state", "year")]) ||
        !setequal(shares$state, provinces) ||
        !setequal(shares$year, historical_years) ||
        nrow(shares) != length(provinces) * length(historical_years)) {
      stop("KOR L1321: invalid or incomplete province/year shares.", call. = FALSE)
    }
    share_check <- stats::aggregate(share ~ year, data = shares, FUN = sum)
    if (any(abs(share_check$share - 1) > tolerance)) {
      stop("KOR L1321: annual shares must sum to one.", call. = FALSE)
    }

    # Include all 17 provinces, as the current C23 profile is positive in all.
    # If a future facility-based input has zero shares, L2321 must decide
    # explicitly which provinces receive a cement sector.
    if (any(shares$share == 0)) {
      message("KOR L1321: zero-share provinces retained; review L2321 sector locations.")
    }

    # ---- 2. Extract the original GCAM national cement data ----------------
    national <- function(name, has_fuel = TRUE) {
      keys <- c("sector", if (has_fuel) "fuel", "year")
      required <- c("GCAM_region_ID", keys, "value")
      x <- get(name)
      require_columns(x, required, name)
      x <- dplyr::ungroup(x)
      x <- x %>% dplyr::filter(GCAM_region_ID == gcamkorea.KOR_CODE,
                               year %in% historical_years) %>%
        dplyr::select(dplyr::all_of(c(keys, "value")))
      if (!nrow(x) || anyNA(x) || !is.numeric(x$value) ||
          any(!is.finite(x$value)) || anyDuplicated(x[keys]) ||
          any(x$sector != "cement")) {
        stop(name, ": invalid or duplicate Korean national rows.", call. = FALSE)
      }
      if (any(x$value < 0)) {
        stop(name, ": negative national values; review upstream accounting.",
             call. = FALSE)
      }
      # No interpolation or silent filling: all calibration years must exist
      # for every sector/fuel combination that the national chunk supplies.
      groups <- setdiff(keys, "year")
      expected <- merge(unique(as.data.frame(x[groups])),
                        data.frame(year = as.integer(MODEL_BASE_YEARS)),
                        by = NULL)
      absent <- dplyr::anti_join(expected, x, by = keys)
      if (nrow(absent)) {
        print(absent)
        stop(name, ": missing national calibration-year keys.", call. = FALSE)
      }
      x
    }

    national_prod <- national("L1321.out_Mt_R_cement_Yh", has_fuel = FALSE)
    national_io <- national("L1321.IO_GJkg_R_cement_F_Yh")
    national_energy <- national("L1321.in_EJ_R_cement_F_Y")

    # The original USA L1321 uses the same IO coefficient for each state.
    # Retain the heat, electricity and limestone coefficients independently
    # of the physical energy input quantities (EJ).
    if (!setequal(unique(national_io$fuel), c("heat", "electricity", "limestone"))) {
      stop("KOR L1321: unexpected national cement IO fuels.", call. = FALSE)
    }

    # ---- 3. Downscale quantities and replicate intensive coefficients -----
    expand_provinces <- function(x, multiply_share) {
      # Each national row is expanded to each province in the same year.
      # A base merge avoids ambiguous many-to-many join warnings; the
      # province/year grid has already been checked for completeness.
      result <- merge(as.data.frame(x), shares, by = "year", sort = FALSE)
      if (nrow(result) != nrow(x) * length(provinces)) {
        stop("KOR L1321: province expansion row count mismatch.", call. = FALSE)
      }
      if (multiply_share) result$value <- result$value * result$share
      result <- tibble::as_tibble(result[c("state", setdiff(names(x), "value"), "value")])
      result %>% dplyr::arrange(state, sector, year)
    }

    L1321.out_Mt_state_cement_Yh <- expand_provinces(national_prod, TRUE)
    L1321.IO_GJkg_state_cement_F_Yh <- expand_provinces(national_io, FALSE)
    L1321.in_EJ_state_cement_F_Y <- expand_provinces(national_energy, TRUE)

    # ---- 4. Verify national conservation and IO consistency ---------------
    check_result <- function(local, target, label, additive = TRUE) {
      keys <- setdiff(names(target), "value")
      if (anyNA(local) || any(!is.finite(local$value)) ||
          any(local$value < 0) || anyDuplicated(local[c("state", keys)])) {
        stop(label, ": invalid provincial rows.", call. = FALSE)
      }
      target <- dplyr::rename(target, national_value = value)
      if (additive) {
        compare <- local %>% dplyr::group_by_at(keys) %>%
          dplyr::summarise(value = sum(value), .groups = "drop")
      } else {
        # IO is intensive. Verify each individual province instead of summing.
        compare <- local
      }
      compare <- dplyr::left_join(compare, target, by = keys)
      if (anyNA(compare$national_value) ||
          any(abs(compare$value - compare$national_value) >
                tolerance * pmax(1, abs(compare$national_value)))) {
        stop(label, ": national consistency check failed.", call. = FALSE)
      }
      message(label, ": maximum discrepancy = ",
              max(abs(compare$value - compare$national_value)))
    }

    check_result(L1321.out_Mt_state_cement_Yh, national_prod,
                 "KOR L1321 production (Mt)")
    check_result(L1321.IO_GJkg_state_cement_F_Yh, national_io,
                 "KOR L1321 IO coefficients (not summed)", additive = FALSE)
    check_result(L1321.in_EJ_state_cement_F_Y, national_energy,
                 "KOR L1321 energy input (EJ)")

    base_year <- MODEL_FINAL_BASE_YEAR
    message("KOR L1321: ", base_year, " provincial cement production (Mt):")
    print(L1321.out_Mt_state_cement_Yh %>%
            dplyr::filter(year == base_year) %>% dplyr::arrange(dplyr::desc(value)),
          n = Inf)
    message("KOR L1321: ", base_year, " national cement energy inputs (EJ):")
    print(national_energy %>% dplyr::filter(year == base_year), n = Inf)
    message("KOR L1321: ", base_year, " national IO coefficients (GJ/kg or kg/kg):")
    print(national_io %>% dplyr::filter(year == base_year), n = Inf)
    message("KOR L1321: output rows = ", nrow(L1321.out_Mt_state_cement_Yh),
            "; IO rows = ", nrow(L1321.IO_GJkg_state_cement_F_Yh),
            "; energy input rows = ", nrow(L1321.in_EJ_state_cement_F_Y))
    message("KOR L1321: maximum annual share sum discrepancy = ",
            max(abs(share_check$share - 1)))
    message("KOR L1321: C23 shipment proxy, not actual cement facility locations.")

    # ---- 5. Add metadata and return legacy outputs -------------------------
    L1321.out_Mt_state_cement_Yh <- L1321.out_Mt_state_cement_Yh %>%
      add_title("Historical cement production by Korean province and year") %>%
      add_units("Mt") %>%
      add_comments("Original GCAM Korean production downscaled using C23 shipment shares; the fixed spatial proxy is not observed cement production.") %>%
      add_legacy_name("L1321.out_Mt_state_cement_Yh") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_cement_share_province",
                     "L1321.out_Mt_R_cement_Yh")

    L1321.IO_GJkg_state_cement_F_Yh <- L1321.IO_GJkg_state_cement_F_Yh %>%
      add_title("Historical cement input-output coefficients by Korean province") %>%
      add_units("GJ/kg and kg/kg") %>%
      add_comments("National heat and electricity intensities and limestone mass coefficient copied unchanged to each province. Process heat is internal to cement production.") %>%
      add_legacy_name("L1321.IO_GJkg_state_cement_F_Yh") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_cement_share_province",
                     "L1321.IO_GJkg_R_cement_F_Yh")

    L1321.in_EJ_state_cement_F_Y <- L1321.in_EJ_state_cement_F_Y %>%
      add_title("Historical cement energy inputs by Korean province, fuel and year") %>%
      add_units("EJ") %>%
      add_comments("National fuel inputs downscaled using C23 shipment shares. All provinces inherit the national fuel mix; national accounting is unchanged.") %>%
      add_legacy_name("L1321.in_EJ_state_cement_F_Y") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_cement_share_province",
                     "L1321.in_EJ_R_cement_F_Y")

    return_data(L1321.out_Mt_state_cement_Yh,
                L1321.IO_GJkg_state_cement_F_Yh,
                L1321.in_EJ_state_cement_F_Y)
  } else {
    stop("Unknown command")
  }
}
