# GCAM-Korea preprocessing: provincial electricity generation and capacity.
# Run from input/gcamdata (project root).
# Inputs: KEPCO annual yearbooks, tables 8-2 and 8-3.
# Verified source layouts: No. 91 (2021), No. 93 (2023), No. 95 (2025).
# Process the 2021 calibration year and 2025 observations; add compatible editions later.
# No extrapolation, national GCAM scaling, or plant efficiency assumptions.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}

input_dir <- file.path(RAW_DIR, "electricity")
generation_file <- file.path(OUTPUT_DIR, "gcamkor_electricity_generation_province.csv")
capacity_file <- file.path(OUTPUT_DIR, "gcamkor_electricity_capacity_province.csv")
input_files <- file.path(input_dir, c(
  "2021년 한국전력통계(제91호).xlsx"
))
if (!all(file.exists(input_files))) {
  stop("Missing KEPCO yearbook: ",
       paste(input_files[!file.exists(input_files)], collapse = ", "), call. = FALSE)
}
region_mapping <- load_region_mapping()

MWh_to_EJ <- 3.6e-9
kW_to_GW <- 1e-6

# Source-specific column positions within each capacity/generation block.
# 'others' and 'renewables_other' deliberately remain separate.
# The latter includes fuel cells, coal gasification, ocean energy and other renewables;
# it is NOT a GCAM fuel category. Pumped storage is not primary hydro.
main_fuels <- c("nuclear", "anthracite", "bituminous", "gas",
                "renewables_total", "refined liquids", "pumped storage", "others")
renew_fuels <- c("hydro", "solar PV", "wind", "biomass", "renewables_other")
final_fuels <- c("nuclear", "coal", "gas", "refined liquids", "hydro",
                 "solar PV", "wind", "biomass", "pumped storage",
                 "renewables_other", "others")

# Used only for validating the existing table format, never to infer missing data.
normalize <- function(x) gsub("[[:space:]]+", "", as.character(x))
assert_close <- function(x, y, context) {
  # Published tables may be rounded independently (absolute source units).
  if (length(x) != length(y) || any(!is.finite(x)) || any(!is.finite(y)) ||
      any(abs(x - y) > pmax(1, 1e-8 * abs(y)))) {
    stop("Totals do not reconcile: ", context, call. = FALSE)
  }
}
parse_values <- function(x, context) {
  value <- suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
  if (anyNA(value) || any(!is.finite(value)) || any(value < 0)) {
    stop("Missing, non-numeric or negative value: ", context, call. = FALSE)
  }
  value
}

find_sheet <- function(file, prefix) {
  sheets <- readxl::excel_sheets(file)
  hit <- sheets[grepl(paste0("^\\s*", prefix, "[.[:space:]]"), sheets, perl = TRUE)]
  if (length(hit) != 1L) {
    stop("Expected one sheet ", prefix, " in ", basename(file), call. = FALSE)
  }
  hit
}

read_table <- function(file, kind) {
  main <- kind == "8-2"
  sheet <- find_sheet(file, kind)
  context <- paste(basename(file), sheet, sep = " / ")
  raw <- readxl::read_excel(file, sheet = sheet,
                            range = if (main) "A1:S60" else "A1:M60",
                            col_names = FALSE, col_types = "text",
                            .name_repair = "minimal")
  # Read actual statistics year from the title, not edition/file name.
  title <- raw[[1L]][1L]
  yr <- regmatches(title, gregexpr("[12][0-9]{3}", title, perl = TRUE))[[1L]]
  if (length(yr) != 1L || is.na(yr)) {
    stop("Cannot identify statistics year: ", context, call. = FALSE)
  }
  year <- as.integer(yr)
  nblock <- if (main) 9L else 6L
  starts <- c(2L, 2L + nblock)
  expected <- if (main) {
    c("원자력", "석탄", "유연탄", "LNG", "신재생", "유류", "양수", "기타", "계")
  } else {
    c("수력", "태양광", "풍력", "바이오", "기타", "계")
  }
  # Locate the unit row rather than assuming an identical row offset:
  # 2021 has an extra blank row above the bilingual table header.
  unit_rows <- which(grepl("발전설비", normalize(raw[[starts[1L]]]), fixed = TRUE) &
                       grepl("kW", normalize(raw[[starts[1L]]]), fixed = TRUE) &
                       grepl("발전량", normalize(raw[[starts[2L]]]), fixed = TRUE) &
                       grepl("MWh", normalize(raw[[starts[2L]]]), fixed = TRUE))
  if (length(unit_rows) != 1L) {
    stop("Cannot identify capacity/generation header row: ", context, call. = FALSE)
  }
  unit_row <- unit_rows[1L]
  fuel_row <- unit_row + 1L
  coal_row <- unit_row + 2L
  # Verify both repeated headers and the units. Refuse silently shifted columns.
  for (k in seq_along(starts)) {
    start <- starts[k]
    heading <- normalize(raw[[start]][unit_row])
    unit <- if (k == 1L) "kW" else "MWh"
    if (is.na(heading) || !grepl(unit, heading, fixed = TRUE)) {
      stop("Unexpected unit/column layout: ", context, call. = FALSE)
    }
    headers <- vapply(seq_len(nblock), function(j) {
      col <- start + j - 1L
      if (main && j == 3L) normalize(raw[[col]][coal_row])
      else normalize(raw[[col]][fuel_row])
    }, character(1))
    ok <- mapply(function(h, e) !is.na(h) && startsWith(h, e),
                 headers, expected, USE.NAMES = FALSE)
    if (main) {
      anth <- normalize(raw[[start + 1L]][coal_row])
      ok[2L] <- ok[2L] && !is.na(anth) && startsWith(anth, "무연탄")
    }
    if (!all(ok)) stop("Unexpected fuel headers: ", context, call. = FALSE)
  }

  # Bilingual region labels e.g. '충남  Chungnam'.
  labels <- trimws(raw[[1L]])
  labels_kr <- trimws(sub("[[:space:]]+[A-Za-z].*$", "", labels))
  province <- map_region(labels_kr, from = "region_kr_short", to = "province",
                         mapping = region_mapping, strict = FALSE)
  # Also accept full Korean names as provided by common.R's mapping CSV.
  missing_map <- is.na(province)
  province[missing_map] <- map_region(labels_kr[missing_map], from = "region_kr",
                                       to = "province", mapping = region_mapping,
                                       strict = FALSE)
  pr <- which(!is.na(province))
  nat <- which(normalize(labels_kr) %in% c("총계", "합계", "전국", "계", "Total"))
  if (length(pr) != nrow(region_mapping) || anyDuplicated(province[pr]) ||
      !setequal(province[pr], region_mapping$province) || length(nat) != 1L) {
    stop("Expected all 17 provinces and one national total: ", context,
         ". Older boundary definitions need a separate rule.", call. = FALSE)
  }
  data_start <- unit_row + if (main) 3L else 2L
  numeric_first <- suppressWarnings(as.numeric(gsub(",", "", raw[[2L]], fixed = TRUE)))
  unknown <- setdiff(which(seq_len(nrow(raw)) >= data_start & is.finite(numeric_first)),
                     c(pr, nat))
  if (length(unknown)) {
    stop("Unrecognized data row: ", context, " / ",
         paste(labels[unknown], collapse = ", "), call. = FALSE)
  }
  pr <- pr[match(region_mapping$province, province[pr])]
  fuels <- if (main) main_fuels else renew_fuels
  read_block <- function(start, measure) {
    rows <- c(pr, nat)
    block <- vapply(seq_len(nblock), function(j) {
      parse_values(raw[[start + j - 1L]][rows],
                   paste(context, measure, j))
    }, numeric(length(rows)))
    rownames(block) <- c(region_mapping$province, "national")
    colnames(block) <- c(fuels, "total")
    assert_close(rowSums(block[, fuels, drop = FALSE]), block[, "total"],
                 paste(context, measure, "row sums"))
    # National totals can differ from provincial sums in the published source.
    # Report discrepancies; retain the regional observations without rescaling.
    regional_sum <- colSums(block[region_mapping$province, , drop = FALSE])
    national_total <- block["national", ]
    difference <- regional_sum - national_total
    flag <- abs(difference) > pmax(1, 1e-8 * abs(national_total))
    if (any(flag)) {
      message("National vs provincial sum discrepancy: ", context, " / ", measure)
      print(data.frame(category = names(difference)[flag],
                       sum_provinces = unname(regional_sum[flag]),
                       national_reported = unname(national_total[flag]),
                       difference = unname(difference[flag])), row.names = FALSE)
    }
    block
  }
  list(year = year,
       capacity = read_block(starts[1L], "capacity"),
       generation = read_block(starts[2L], "generation"))
}

process_yearbook <- function(file) {
  a <- read_table(file, "8-2")
  b <- read_table(file, "8-3")
  if (a$year != b$year) stop("Years differ between tables: ", basename(file))
  merge_blocks <- function(measure) {
    x <- a[[measure]]
    y <- b[[measure]]
    assert_close(x[, "renewables_total"], y[, "total"],
                 paste(basename(file), measure, "renewable totals 8-2 vs 8-3"))
    combined <- cbind(nuclear = x[, "nuclear"],
                      coal = x[, "anthracite"] + x[, "bituminous"],
                      gas = x[, "gas"],
                      "refined liquids" = x[, "refined liquids"],
                      y[, c("hydro", "solar PV", "wind", "biomass"), drop = FALSE],
                      "pumped storage" = x[, "pumped storage"],
                      renewables_other = y[, "renewables_other"],
                      others = x[, "others"])
    stopifnot(identical(colnames(combined), final_fuels))
    assert_close(rowSums(combined), x[, "total"],
                 paste(basename(file), measure, "combined totals"))
    province_values <- combined[region_mapping$province, , drop = FALSE]
    do.call(rbind, lapply(final_fuels, function(fuel) {
      data.frame(province = region_mapping$province, fuel = fuel, year = a$year,
                 value = unname(province_values[, fuel]), stringsAsFactors = FALSE)
    }))
  }
  list(year = a$year, capacity = merge_blocks("capacity"),
       generation = merge_blocks("generation"))
}

# Parse and validate every workbook before writing either output.
tables <- lapply(input_files, process_yearbook)
observed_years <- vapply(tables, function(x) x$year, integer(1))
if (anyDuplicated(observed_years)) {
  stop("Duplicate statistics year in yearbooks: ",
       paste(observed_years[duplicated(observed_years)], collapse = ", "), call. = FALSE)
}
generation <- do.call(rbind, lapply(tables, function(x) x$generation))
capacity <- do.call(rbind, lapply(tables, function(x) x$capacity))
sort_data <- function(x) {
  x <- x[order(x$year, match(x$province, region_mapping$province),
               match(x$fuel, final_fuels)), ]
  rownames(x) <- NULL
  stopifnot(nrow(x) == 17L * length(final_fuels) * length(observed_years),
            !anyNA(x), all(is.finite(x$value)), all(x$value >= 0),
            !anyDuplicated(x[c("province", "fuel", "year")]))
  x
}
generation <- sort_data(generation)
capacity <- sort_data(capacity)
stopifnot(identical(generation[1:3], capacity[1:3]))

# Diagnostic only: year-end capacity is not annual-average capacity.
# Generation/positive capacity may imply utilization above 100% if plants
# retired during the year, or source coverage differs. Preserve source values.
validation_capacity_factor <- generation[1:3]
validation_capacity_factor$generation_MWh <- generation$value
validation_capacity_factor$capacity_kW <- capacity$value
hours <- ifelse((generation$year %% 4 == 0 & generation$year %% 100 != 0) |
                  generation$year %% 400 == 0, 8784, 8760)
validation_capacity_factor$capacity_factor <- ifelse(
  capacity$value > 0,
  generation$value * 1000 / capacity$value / hours,
  NA_real_
)
flags <- (capacity$value == 0 & generation$value > 0) |
  (!is.na(validation_capacity_factor$capacity_factor) &
     validation_capacity_factor$capacity_factor > 1)
if (any(flags)) {
  message("Review source generation/capacity inconsistencies (not corrected):")
  print(validation_capacity_factor[flags, ], row.names = FALSE)
}

generation$value <- generation$value * MWh_to_EJ
capacity$value <- capacity$value * kW_to_GW
source_text <- paste("KEPCO Statistics of Electric Power in Korea, tables 8-2 and 8-3;",
                     paste(sort(observed_years), collapse = ", "))
description <- paste(
  "Observed years only; source regional totals retained without national rescaling.",
  "Coal combines anthracite and bituminous coal; gas is LNG; oil is refined liquids.",
  "Hydro excludes pumped storage; solar PV is photovoltaic; biomass includes bio-heavy oil.",
  "Renewables subtotal replaced by breakdown, not added.",
  "Pumped storage, renewables_other and others retained as source categories;",
  "not final GCAM fuel mapping. Waste classification changed in 2020.",
  "No calibration, historic interpolation or correction for own-use/CHP."
)
write_gcam_csv(generation, generation_file,
               title = "Korea annual electricity generation by province and fuel",
               units = "EJ", source = source_text,
               description = paste(description, "Converted from MWh (1 MWh = 3.6e-9 EJ)."),
               col_types = "ccin")
write_gcam_csv(capacity, capacity_file,
               title = "Korea year-end electricity capacity by province and fuel",
               units = "GW", source = source_text,
               description = paste(description, "Converted from kW (1 kW = 1e-6 GW)."),
               col_types = "ccin")

message("Created: ", generation_file, " (", nrow(generation), " rows)")
message("Created: ", capacity_file, " (", nrow(capacity), " rows)")
message("Observed years: ", paste(sort(observed_years), collapse = ", "))
missing_base <- setdiff(c(1975L, 1990L, 2005L, 2010L, 2015L, 2021L), observed_years)
if (length(missing_base)) {
  message("Missing GCAM model base years (not filled): ", paste(missing_base, collapse = ", "))
}
print(aggregate(value ~ year + fuel, generation, sum), row.names = FALSE)
print(aggregate(value ~ year + fuel, capacity, sum), row.names = FALSE)
