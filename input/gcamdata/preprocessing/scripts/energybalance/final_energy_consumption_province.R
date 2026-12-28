# GCAM-Korea preprocessing: provincial final energy consumption
# Run from input/gcamdata (project root).
# Source: 2025 Regional Energy Statistical Yearbook, tables I-7-6 to I-7-9.
# Observed years: 2011-2024 (2024 provisional).
# Preserve published final energy categories; do not calibrate or extrapolate.
# Output is in EJ on the reported calorific basis (not an HHV-LHV correction).

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}

input_file <- file.path(RAW_DIR, "energybalance", "2025_지역에너지통계연보.xlsx")
output_file <- file.path(OUTPUT_DIR, "gcamkor_final_energy_consumption_province.csv")
region_mapping <- load_region_mapping()

observed_years <- 2011:2024
ktoe_to_EJ <- 4.1868e-5

# Sheet-specific columns (exclude the published Total column).
# Keep heat separate; do not assign renewables_and_others to biomass.
# Petroleum includes any non-energy uses in the source.
# Gas includes natural gas and/or city gas according to source definitions.
sheet_specs <- list(
  list(sheet = "Ⅰ-7-6", sector = "industry",
       headers = c("석탄", "석유", "가스", "전력", "신재생 및 기타"),
       fuels = c("coal", "refined liquids", "gas", "electricity", "renewables_and_others")),
  list(sheet = "Ⅰ-7-7", sector = "trn_all",
       headers = c("석유", "도시가스", "전력", "신재생 및 기타"),
       fuels = c("refined liquids", "gas", "electricity", "renewables_and_others")),
  list(sheet = "Ⅰ-7-8", sector = "resid_comm",
       headers = c("석탄", "석유제품", "도시가스", "전력", "열에너지", "신재생 및 기타"),
       fuels = c("coal", "refined liquids", "gas", "electricity", "heat", "renewables_and_others")),
  list(sheet = "Ⅰ-7-9", sector = "public",
       headers = c("석탄", "석유제품", "도시가스", "전력", "열에너지", "신재생 및 기타"),
       fuels = c("coal", "refined liquids", "gas", "electricity", "heat", "renewables_and_others"))
)

# Local helpers specific to the yearbook layout.
# Shared region mapping and CSV writing are handled by common.R.
normalize_header <- function(x) {
  trimws(sub("[0-9]+$", "", trimws(x)))
}

parse_energy <- function(x, context) {
  value <- suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
  if (anyNA(value) || any(!is.finite(value)) || any(value < 0)) {
    stop("Missing, invalid or negative energy value: ", context, call. = FALSE)
  }
  value
}

read_final_energy_sheet <- function(spec) {
  raw <- readxl::read_excel(input_file, sheet = spec$sheet,
                            col_names = FALSE, col_types = "text",
                            .name_repair = "minimal")
  if (ncol(raw) < 2L + length(spec$fuels)) {
    stop("Unexpected number of columns: ", spec$sheet, call. = FALSE)
  }
  # Guard against accidental changes to workbook's column layout.
  header_match <- normalize_header(raw[[2L]]) == "합계"
  for (j in seq_along(spec$headers)) {
    header_match <- header_match &
      normalize_header(raw[[j + 2L]]) == spec$headers[j]
  }
  if (length(which(header_match)) != 1L) {
    stop("Unexpected fuel header: ", spec$sheet, call. = FALSE)
  }

  labels <- trimws(raw[[1L]])
  is_year <- !is.na(labels) & grepl("^[0-9]{4}[pP]?$", labels)
  year_rows <- which(is_year)
  if (length(year_rows) == 0L) {
    stop("No year headings: ", spec$sheet, call. = FALSE)
  }

  # The year header doubles as a nationwide total. Carry year downward
  # for the following province rows, including 2024p -> 2024.
  year <- rep(NA_integer_, nrow(raw))
  current_year <- NA_integer_
  for (i in seq_len(nrow(raw))) {
    if (is_year[i]) current_year <- as.integer(substr(labels[i], 1L, 4L))
    year[i] <- current_year
  }

  is_province <- !is.na(labels) & labels %in% region_mapping$region_kr_short
  numeric_total <- suppressWarnings(as.numeric(gsub(",", "", trimws(raw[[2L]]), fixed = TRUE)))
  unknown <- !is.na(year) & is.finite(numeric_total) & !is_year & !is_province
  if (any(unknown)) {
    stop("Unrecognized regional data row in ", spec$sheet, ": ",
         paste(unique(labels[unknown]), collapse = ", "), call. = FALSE)
  }

  pr <- which(is_province)
  if (anyNA(year[pr])) stop("Regional data without year: ", spec$sheet, call. = FALSE)
  province_data <- data.frame(
    province = map_region(labels[pr], from = "region_kr_short",
                          to = "province", mapping = region_mapping),
    year = year[pr], stringsAsFactors = FALSE
  )
  national_data <- data.frame(year = year[year_rows])

  for (j in seq_along(spec$fuels)) {
    fuel <- spec$fuels[j]
    province_data[[fuel]] <- parse_energy(raw[[j + 2L]][pr], paste(spec$sheet, fuel))
    national_data[[fuel]] <- parse_energy(raw[[j + 2L]][year_rows], paste(spec$sheet, fuel, "national"))
  }

  if (anyDuplicated(province_data[c("province", "year")]) ||
      anyDuplicated(national_data$year)) {
    stop("Duplicate source key: ", spec$sheet, call. = FALSE)
  }
  if (!identical(sort(unique(province_data$year)), observed_years)) {
    stop("Unexpected provincial year coverage: ", spec$sheet, call. = FALSE)
  }

  # Validate provincial rows against each published Total (in ktoe).
  reported_total <- parse_energy(raw[[2L]][pr], paste(spec$sheet, "provincial totals"))
  row_difference <- rowSums(province_data[spec$fuels]) - reported_total
  # The source is rounded to 3 decimals; allow up to 0.01 ktoe.
  if (any(abs(row_difference) > 0.01)) {
    stop("Fuel components do not sum to reported province total: ", spec$sheet,
         call. = FALSE)
  }

  # Before 2014 the source includes Sejong in Chungnam. Keep Chungnam
  # as published and insert structural-zero Sejong rows for the model.
  # These are not estimates under modern administrative boundaries.
  for (yr in observed_years) {
    missing <- setdiff(region_mapping$province,
                       province_data$province[province_data$year == yr])
    if (yr < 2014L && identical(missing, "SJ")) {
      new <- province_data[1L, , drop = FALSE]
      new$province <- "SJ"
      new$year <- yr
      new[spec$fuels] <- 0
      province_data <- rbind(province_data, new)
    } else if (length(missing)) {
      stop("Unexpected missing province in ", spec$sheet, " / ", yr, ": ",
           paste(missing, collapse = ", "), call. = FALSE)
    }
  }

  # Long format. Keep only fuel/sector pairs actually reported in the
  # source; do not invent zero values for unreported heat etc.
  long <- do.call(rbind, lapply(spec$fuels, function(fuel) {
    data.frame(province = province_data$province,
               sector = spec$sector, fuel = fuel,
               year = province_data$year,
               value = province_data[[fuel]],
               stringsAsFactors = FALSE)
  }))

  national_long <- do.call(rbind, lapply(spec$fuels, function(fuel) {
    data.frame(sector = spec$sector, fuel = fuel,
               year = national_data$year,
               national_reported_ktoe = national_data[[fuel]],
               stringsAsFactors = FALSE)
  }))
  national_long <- national_long[national_long$year %in% observed_years, , drop = FALSE]

  stopifnot(nrow(long) == length(region_mapping$province) *
              length(observed_years) * length(spec$fuels),
            !anyNA(long),
            !anyDuplicated(long[c("province", "sector", "fuel", "year")]))

  list(province = long, national = national_long)
}

tables <- lapply(sheet_specs, read_final_energy_sheet)
consumption <- do.call(rbind, lapply(tables, function(x) x$province))
national_reported <- do.call(rbind, lapply(tables, function(x) x$national))

# Compare regional sums to national totals before conversion.
# The source national total includes other areas, and since 2019 regional
# public city gas is included in the residential-commercial category.
# Do not rescale published provincial values to national totals here.
validation_national <- aggregate(value ~ sector + fuel + year, consumption, sum)
names(validation_national)[names(validation_national) == "value"] <- "province_total_ktoe"
validation_national <- merge(validation_national, national_reported,
                             by = c("sector", "fuel", "year"), all = TRUE)
stopifnot(!anyNA(validation_national))
validation_national$difference_ktoe <-
  validation_national$province_total_ktoe - validation_national$national_reported_ktoe
validation_national$flag <- abs(validation_national$difference_ktoe) >
  pmax(1, 0.01 * abs(validation_national$national_reported_ktoe))
if (any(validation_national$flag)) {
  message("Review national vs. province discrepancies (> 1 ktoe AND > 1%):")
  print(validation_national[validation_national$flag, ], row.names = FALSE)
  message("Published regional values retained without adjustment.")
}

# Convert the reported energy units to EJ; calorific basis unchanged.
consumption$value <- consumption$value * ktoe_to_EJ
consumption$year <- as.integer(consumption$year)
sector_order <- vapply(sheet_specs, function(x) x$sector, character(1))
fuel_order <- c("coal", "refined liquids", "gas", "electricity", "heat", "renewables_and_others")
consumption <- consumption[order(consumption$year,
                                 match(consumption$province, region_mapping$province),
                                 match(consumption$sector, sector_order),
                                 match(consumption$fuel, fuel_order)), ]
rownames(consumption) <- NULL

n_pairs <- sum(vapply(sheet_specs, function(x) length(x$fuels), integer(1)))
stopifnot(nrow(consumption) == 17L * length(observed_years) * n_pairs,
          !anyNA(consumption), all(is.finite(consumption$value)),
          all(consumption$value >= 0),
          !anyDuplicated(consumption[c("province", "sector", "fuel", "year")]))

write_gcam_csv(
  data = consumption, path = output_file,
  title = "Korea final energy consumption by province, sector and fuel",
  units = "EJ",
  source = "2025 Regional Energy Statistical Yearbook, tables I-7-6 to I-7-9",
  description = paste(
    "Observed 2011-2024; 2024 provisional.",
    "Converted from ktoe (1 ktoe = 4.1868e-5 EJ); source calorific basis unchanged.",
    "Before 2014 Sejong included in Chungnam; separate Sejong rows are structural zero.",
    "Since 2019 provincial public city gas included in residential-commercial.",
    "Heat retained separately; petroleum includes source non-energy uses.",
    "Renewables and others not disaggregated; unreported combinations omitted.",
    "Published province values preserved; nationwide totals not used to rescale.",
    "No historical extrapolation or GCAM calibration."
  ),
  col_types = "cccin"
)

message("Created: ", output_file, " (", nrow(consumption), " rows)")
print(aggregate(value ~ year + sector, consumption, sum), row.names = FALSE)
