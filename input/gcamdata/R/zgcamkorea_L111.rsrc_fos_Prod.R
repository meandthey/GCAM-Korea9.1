# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.
# GCAM-Korea adaptation of zgcamusa_L111.rsrc_fos_Prod.R (GCAM 9.1).
# Development-stage regional allocation: not measured regional reserves.
# Remove the original USA chunk from R/ when enabling this replacement.

#' module_gcamkorea_L111.rsrc_fos_Prod
#' Downscale national fossil production and resource curves to Korean provinces.
#' @param command API command to execute
#' @param ... other optional parameters
#' @return Declared input/output names or the three generated tibbles.
module_gcamkorea_L111.rsrc_fos_Prod <- function(command, ...) {
  if (command == driver.DECLARE_INPUTS) {
    return(c(FILE = "gcam-usa/states_subregions",
             FILE = "gcam-usa/gcamkor_primary_energy_prod_share_province",
             FILE = "gcam-usa/gcamkor_fossil_resource_share_province",
             FILE = "gcam-usa/A10.ResSubresourceProdLifetime_USA",
             "L111.Prod_EJ_R_F_Yh",
             "L111.RsrcCurves_EJ_R_Ffos"))
  } else if (command == driver.DECLARE_OUTPUTS) {
    # Legacy output names retained for downstream L211 compatibility.
    return(c("L111.ResCurves_EJ_R_Ffos_USA",
             "L111.Prod_EJ_R_F_Yh_USA",
             "L211.ReserveCalReserve"))
  } else if (command == driver.MAKE) {
    all_data <- list(...)[[1]]
    mapping <- get_data(all_data, "gcam-usa/states_subregions", strip_attributes = TRUE)
    prod_share <- get_data(all_data, "gcam-usa/gcamkor_primary_energy_prod_share_province", strip_attributes = TRUE)
    rsrc_share <- get_data(all_data, "gcam-usa/gcamkor_fossil_resource_share_province", strip_attributes = TRUE)
    lifetime <- get_data(all_data, "gcam-usa/A10.ResSubresourceProdLifetime_USA", strip_attributes = TRUE)
    national_prod <- get_data(all_data, "L111.Prod_EJ_R_F_Yh", strip_attributes = TRUE)
    national_curve <- get_data(all_data, "L111.RsrcCurves_EJ_R_Ffos", strip_attributes = TRUE)

    # ---- 0. Settings and input validation -----------------------------------
    if (!exists("gcamkorea.KOR_CODE", inherits = TRUE)) {
      stop("Define gcamkorea.KOR_CODE in constants.R.", call. = FALSE)
    }
    stopifnot(length(gcamkorea.KOR_CODE) == 1L, gcamkorea.KOR_CODE == 28)
    tol <- 1e-9
    years <- as.integer(HISTORICAL_YEARS)
    base_years <- as.integer(MODEL_BASE_YEARS)
    stopifnot(all(base_years %in% years), !anyDuplicated(years))
    require_columns <- function(x, cols, label) {
      if (!all(cols %in% names(x))) stop(label, " missing: ",
        paste(setdiff(cols, names(x)), collapse = ", "), call. = FALSE)
    }
    nonnegative <- function(x, label) {
      if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x < -tol)) {
        stop("Invalid numeric values in ", label, call. = FALSE)
      }
      pmax(x, 0)
    }
    close_enough <- function(x, y) {
      abs(x - y) <= tol * pmax(1, abs(x), abs(y))
    }
    require_columns(mapping, "state", "states_subregions")
    provinces <- as.character(mapping$state)
    stopifnot(length(provinces) == 17L, !anyNA(provinces),
              all(nzchar(provinces)), !anyDuplicated(provinces))
    require_columns(prod_share, c("province", "energy_source", "year", "share"),
                    "primary energy production shares")
    require_columns(rsrc_share, c("province", "resource", "subresource", "share"),
                    "resource shares")
    require_columns(lifetime, c("resource", "reserve.subresource", "avg.prod.lifetime"),
                    "resource lifetimes")
    require_columns(national_prod, c("GCAM_region_ID", "fuel", "technology", "year", "value"),
                    "national production")
    require_columns(national_curve, c("GCAM_region_ID", "resource", "subresource",
                                      "grade", "available", "extractioncost"), "national curves")

    # Map national categories to existing USA reserve-subresource labels.
    # This does not assert a geological classification: use these as
    # provisional model technology labels and retain L211 compatibility.
    types <- tibble::tibble(
      resource = c("coal", "natural gas", "crude oil", "crude oil"),
      subresource = c("coal", "natural gas", "crude oil", "unconventional oil"),
      reserve.subresource = c("underground mining", "offshore gas",
                              "offshore oil", "onshore unconventional heavy oil")
    )

    # Validate and align one share vector to the 17 province codes.
    align_share <- function(x, label, allow_zero = FALSE) {
      if (nrow(x) != length(provinces) || anyDuplicated(x$province) ||
          !setequal(x$province, provinces)) {
        stop("Incomplete or duplicated provinces: ", label, call. = FALSE)
      }
      s <- nonnegative(x$share[match(provinces, x$province)], label)
      if (any(s > 1 + tol)) stop("Share exceeds 1: ", label, call. = FALSE)
      total <- sum(s)
      if (allow_zero && total == 0) return(s)
      if (!close_enough(total, 1)) stop("Shares do not sum to 1: ", label, call. = FALSE)
      s / total
    }

    # National production includes a distinct technology for unconventional oil.
    # Korea has no observed unconventional production in the current data;
    # if no such series exists, treat it as zero, not conventional oil.
    np <- national_prod[national_prod$GCAM_region_ID == gcamkorea.KOR_CODE &
                          national_prod$fuel %in% unique(types$resource) &
                          national_prod$year %in% years, , drop = FALSE]
    if (!nrow(np)) stop("No Korean national production data.", call. = FALSE)
    np$value <- nonnegative(np$value, "Korean national production")
    np$resource <- as.character(np$fuel)
    np$subresource <- as.character(np$technology)
    unknown <- dplyr::anti_join(dplyr::distinct(np, resource, subresource),
                                types, by = c("resource", "subresource"))
    if (nrow(unknown)) stop("Unrecognized national production technology.", call. = FALSE)
    np <- np %>%
      dplyr::group_by(resource, subresource, year) %>%
      dplyr::summarise(value = sum(value), .groups = "drop")

    nc <- national_curve[national_curve$GCAM_region_ID == gcamkorea.KOR_CODE &
                           national_curve$resource %in% unique(types$resource), , drop = FALSE]
    nc <- dplyr::select(nc, resource, subresource, grade, available, extractioncost)
    if (!nrow(nc) || anyDuplicated(nc[c("resource", "subresource", "grade")])) {
      stop("Missing or duplicate Korean national curve grades.", call. = FALSE)
    }
    nc$available <- nonnegative(nc$available, "national curve availability")
    nc$extractioncost <- nonnegative(nc$extractioncost, "national curve costs")
    if (nrow(dplyr::anti_join(dplyr::distinct(nc, resource, subresource), types,
                              by = c("resource", "subresource")))) {
      stop("Unrecognized national curve subresource.", call. = FALSE)
    }

    ps <- prod_share[prod_share$energy_source %in% c("coal", "natural gas"), , drop = FALSE]
    if (anyNA(ps$year) || anyDuplicated(ps[c("province", "energy_source", "year")])) {
      stop("Missing year or duplicated production-share rows.", call. = FALSE)
    }
    # Store only positive-total observed share vectors. For missing years
    # (including pre-2011), use nearest valid observations and interpolation.
    # Exchange shares only, never fabricate national production.
    observed_shares <- function(source) {
      z <- ps[ps$energy_source == source, , drop = FALSE]
      yr <- sort(unique(z$year))
      if (!length(yr)) stop("Missing production share series: ", source)
      mat <- vapply(yr, function(y) align_share(z[z$year == y, , drop = FALSE],
                  paste(source, y), allow_zero = TRUE), numeric(length(provinces)))
      keep <- colSums(mat) > 0
      if (!any(keep)) stop("No positive share observations for ", source)
      list(year = yr[keep], share = mat[, keep, drop = FALSE])
    }
    obs <- list(coal = observed_shares("coal"),
                "natural gas" = observed_shares("natural gas"))
    annual_shares <- function(source) {
      o <- obs[[source]]
      if (length(o$year) == 1L) {
        return(matrix(o$share[, 1L], nrow = length(provinces), ncol = length(years)))
      }
      mat <- t(vapply(seq_along(provinces), function(i) {
        stats::approx(o$year, o$share[i, ], xout = years, rule = 2)$y
      }, numeric(length(years))))
      sweep(mat, 2L, colSums(mat), "/")
    }
    observed_annual <- lapply(names(obs), annual_shares)
    names(observed_annual) <- names(obs)

    # ---- 1. Provincial production (EJ/year) --------------------------------
    prod_parts <- reserve_parts <- curve_parts <- accounting <- vector("list", nrow(types))
    for (k in seq_len(nrow(types))) {
      kind <- types[k, ]
      r <- kind$resource
      s <- kind$subresource
      rs <- kind$reserve.subresource
      label <- paste(r, s, sep = " / ")

      # One resource proxy vector for future supply, all national cost grades.
      q <- rsrc_share[rsrc_share$resource == r & rsrc_share$subresource == s, , drop = FALSE]
      alloc <- align_share(q, paste("resource", label))

      p <- np[np$resource == r & np$subresource == s, , drop = FALSE]
      if (!nrow(p) && s == "unconventional oil") {
        totals <- rep(0, length(years))
      } else {
        if (!setequal(p$year, years)) {
          stop("Missing national historical years: ", label, " (",
               paste(setdiff(years, p$year), collapse = ", "), ")", call. = FALSE)
        }
        totals <- p$value[match(years, p$year)]
      }

      # Coal/gas use time-varying production share. Oil has no observed
      # regional production data: use the explicitly provisional resource
      # share proxy (currently 2021 natural gas shares) in all years.
      shares <- if (r %in% names(observed_annual)) observed_annual[[r]] else
        matrix(alloc, nrow = length(provinces), ncol = length(years))
      stopifnot(all(close_enough(colSums(shares), 1)))
      prod_matrix <- sweep(shares, 2L, totals, "*")
      stopifnot(all(close_enough(colSums(prod_matrix), totals)))

      # ---- 2. Historical reserve additions using original GCAM helper ------
      life <- lifetime[lifetime$resource == r &
                         lifetime$reserve.subresource == rs, , drop = FALSE]
      if (nrow(life) != 1L || !is.finite(life$avg.prod.lifetime) ||
          life$avg.prod.lifetime <= 0) {
        stop("Missing or invalid resource lifetime: ", rs, call. = FALSE)
      }
      # For all-zero calibration production, avoid unnecessary back-calculation.
      hist <- lapply(seq_along(provinces), function(i) {
        values <- prod_matrix[i, ]
        if (all(values[match(base_years, years)] == 0)) {
          return(tibble::tibble(year = base_years, value = rep(0, length(base_years))))
        }
        h <- resource_reserve_back_calculate(tibble::tibble(
          year = years, value = as.numeric(values),
          lifetime = rep(life$avg.prod.lifetime, length(years))))
        stopifnot(!anyDuplicated(h$year), setequal(h$year, base_years))
        h$value <- nonnegative(h$value, paste("historical reserve", label, provinces[i]))
        h
      })
      hist_total <- vapply(hist, function(h) sum(h$value), numeric(1))
      historical_national <- sum(hist_total)

      # ---- 3. Preserve national total resource potential -----------------
      # Core L210 treats national curve as lifetime resource potential (not
      # remaining reserves). As in USA, account for history FIRST and remove
      # the historical requirement from the cheapest national grades.
      # If historical reserves exceed potential, extend only to the historic
      # requirement (core L210 deficit convention); no extra future resource.
      g <- nc[nc$resource == r & nc$subresource == s, , drop = FALSE]
      if (!nrow(g)) stop("No national curve for ", label, call. = FALSE)
      g <- g[order(g$extractioncost, g$grade), , drop = FALSE]
      national_available <- sum(g$available)
      remaining_cumulative <- pmax(cumsum(g$available) - historical_national, 0)
      remaining <- pmax(diff(c(0, remaining_cumulative)), 0)
      future_total <- sum(remaining)
      deficit <- max(historical_national - national_available, 0)
      stopifnot(close_enough(historical_national + future_total,
                             max(national_available, historical_national)))
      if (deficit > tol) {
        message("KOR L111: historic reserve deficit for ", label, " = ",
                signif(deficit, 7), " EJ; extend to history only.")
      }

      # Region/subresource exists only if production or resource availability
      # is positive; do not create resource sectors in all zero provinces.
      active <- which(rowSums(prod_matrix) > 0 | hist_total > 0 | alloc * future_total > 0)

      # Historical rows use original helper additions; this is gross vintage
      # reserve, not cumulative historical physical extraction.
      prod_parts[[k]] <- dplyr::bind_rows(lapply(active, function(i)
        tibble::tibble(region = provinces[i], resource = r, reserve.subresource = rs,
                       year = years, value = as.numeric(prod_matrix[i, ]))))
      reserve_parts[[k]] <- dplyr::bind_rows(lapply(active, function(i)
        tibble::tibble(region = provinces[i], resource = r, reserve.subresource = rs,
                       year = as.integer(hist[[i]]$year), value = hist[[i]]$value)))

      # Retain the national costs for residual grades. Construct grade.hist
      # slightly below the national minimum (development assumption), and a
      # terminal zero-availability grade at 110% of the last grade cost.
      positive_grades <- which(remaining > 0)
      base_cost <- min(g$extractioncost)
      hist_cost <- 0.9 * base_cost
      if (base_cost <= 0) {
        stop("Non-positive starting extraction cost for ", label,
             "; specify a valid historical grade cost.", call. = FALSE)
      }
      curve_parts[[k]] <- dplyr::bind_rows(lapply(active, function(i) {
        use <- if (alloc[i] > 0) positive_grades else integer(0)
        amounts <- c(hist_total[i], remaining[use] * alloc[i])
        costs <- c(hist_cost, g$extractioncost[use])
        if (any(diff(costs) <= 0)) {
          stop("Non-increasing resource grade costs: ", label, call. = FALSE)
        }
        tibble::tibble(region = provinces[i], resource = r, reserve.subresource = rs,
          grade = c("grade.hist", paste0("grade.", seq_len(length(use) + 1L))),
          available = c(amounts, 0),
          extractioncost = c(costs, tail(costs, 1L) * 1.1))
      }))

      computed <- if (length(active)) sum(curve_parts[[k]]$available) else 0
      stopifnot(close_enough(computed, max(national_available, historical_national)))
      accounting[[k]] <- tibble::tibble(resource = r, subresource = s,
        national_curve_EJ = national_available, historical_reserve_EJ = historical_national,
        remaining_EJ = future_total, historical_deficit_EJ = deficit,
        output_curve_EJ = computed)
    }

    # ---- 4. Assemble and validate the legacy output tables ------------------
    L111.Prod_EJ_R_F_Yh_USA <- dplyr::bind_rows(prod_parts) %>%
      dplyr::arrange(region, resource, reserve.subresource, year)
    L211.ReserveCalReserve <- dplyr::bind_rows(reserve_parts) %>%
      dplyr::arrange(region, resource, reserve.subresource, year)
    L111.ResCurves_EJ_R_Ffos_USA <- dplyr::bind_rows(curve_parts) %>%
      dplyr::arrange(region, resource, reserve.subresource, extractioncost)
    stopifnot(nrow(L111.Prod_EJ_R_F_Yh_USA) > 0L,
              nrow(L211.ReserveCalReserve) > 0L,
              nrow(L111.ResCurves_EJ_R_Ffos_USA) > 0L,
              !anyNA(L111.Prod_EJ_R_F_Yh_USA), !anyNA(L211.ReserveCalReserve),
              !anyNA(L111.ResCurves_EJ_R_Ffos_USA),
              !anyDuplicated(L111.Prod_EJ_R_F_Yh_USA[c("region","resource","reserve.subresource","year")]),
              !anyDuplicated(L211.ReserveCalReserve[c("region","resource","reserve.subresource","year")]),
              !anyDuplicated(L111.ResCurves_EJ_R_Ffos_USA[c("region","resource","reserve.subresource","grade")]))

    # Check historical reserve totals match grade.hist at each active region.
    h1 <- L211.ReserveCalReserve %>%
      dplyr::group_by(region, resource, reserve.subresource) %>%
      dplyr::summarise(value = sum(value), .groups = "drop")
    h2 <- L111.ResCurves_EJ_R_Ffos_USA %>%
      dplyr::filter(grade == "grade.hist") %>%
      dplyr::select(region, resource, reserve.subresource, available)
    hcheck <- dplyr::full_join(h1, h2, by = c("region", "resource", "reserve.subresource"))
    stopifnot(!anyNA(hcheck), all(close_enough(hcheck$value, hcheck$available)))

    # Audit output is printed, not declared as a new chunk product.
    message("KOR L111 fossil resource accounting (EJ):")
    print(dplyr::bind_rows(accounting), n = Inf, width = Inf)

    # ---- 5. GCAM data attributes and return ---------------------------------
    L111.Prod_EJ_R_F_Yh_USA <- L111.Prod_EJ_R_F_Yh_USA %>%
      add_title("Historical Korean province fossil production") %>%
      add_units("EJ/year") %>%
      add_comments("National production downscaled using observed coal/gas shares and provisional oil proxy. Earlier years use nearest valid production share.") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_primary_energy_prod_share_province",
                     "gcam-usa/gcamkor_fossil_resource_share_province",
                     "L111.Prod_EJ_R_F_Yh")

    L211.ReserveCalReserve <- L211.ReserveCalReserve %>%
      add_title("Historical reserve additions by Korean province and resource") %>%
      add_units("EJ") %>%
      add_comments("Back-calculated with original GCAM helper and reserve-subresource lifetimes.") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_primary_energy_prod_share_province",
                     "gcam-usa/gcamkor_fossil_resource_share_province",
                     "gcam-usa/A10.ResSubresourceProdLifetime_USA",
                     "L111.Prod_EJ_R_F_Yh", "L111.RsrcCurves_EJ_R_Ffos")

    L111.ResCurves_EJ_R_Ffos_USA <- L111.ResCurves_EJ_R_Ffos_USA %>%
      add_title("Korean province fossil resource supply curves") %>%
      add_units("available: EJ; extractioncost: 1975$/GJ") %>%
      add_comments("Development proxy: remove historical reserve additions from lowest-cost national grades; distribute remainder by production-based resource shares. Extend only to historical reserve requirement if needed.") %>%
      add_precursors("gcam-usa/states_subregions",
                     "gcam-usa/gcamkor_primary_energy_prod_share_province",
                     "gcam-usa/gcamkor_fossil_resource_share_province",
                     "gcam-usa/A10.ResSubresourceProdLifetime_USA",
                     "L111.Prod_EJ_R_F_Yh", "L111.RsrcCurves_EJ_R_Ffos")

    return_data(L111.ResCurves_EJ_R_Ffos_USA,
                L111.Prod_EJ_R_F_Yh_USA,
                L211.ReserveCalReserve)
  } else {
    stop("Unknown command")
  }
}
