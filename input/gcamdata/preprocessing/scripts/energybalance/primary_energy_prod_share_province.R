# GCAM-Korea: province shares of primary energy production
# Run from the gcamdata root (not the R directory).
# Raw file: preprocessing/rawData/energybalance/2025_지역에너지통계연보.xlsx
# Source: 2025 Regional Energy Statistical Yearbook, sheet I-2.
# Observed province data: 2011-2024 (2024 provisional).
# The share denominator is the sum of the 17 modeled provinces, NOT
# the published nationwide total (which also includes other areas).
# No oil series is reported in this table; do not use petroleum supply.
# No historical extrapolation or resource-reserve allocation is done here.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}

input_file <- file.path(RAW_DIR, "energybalance", "2025_지역에너지통계연보.xlsx")
output_file <- file.path(OUTPUT_DIR, "gcamkor_primary_energy_prod_share_province.csv")
sheet_name <- "Ⅰ-2"

region_mapping <- load_region_mapping()

raw <- readxl::read_excel(input_file, sheet = sheet_name,
                         col_names = FALSE, col_types = "text",
                         .name_repair = "minimal")
if (ncol(raw) < 7L || !any(grepl("1차에너지 생산", raw[[1]], fixed = TRUE), na.rm = TRUE)) {
  stop("Unexpected yearbook sheet layout.", call. = FALSE)
}
label <- trimws(raw[[1]])
header <- which(trimws(raw[[3]]) == "석탄" &
                trimws(raw[[4]]) == "천연가스" &
                trimws(raw[[5]]) == "수력" &
                trimws(raw[[6]]) == "원자력" &
                grepl("신재생 및 기타", raw[[7]], fixed = TRUE))
if (length(header) != 1L) stop("Unexpected energy source columns.", call. = FALSE)

energy_sources <- c("coal", "natural gas", "hydro", "nuclear",
                    "renewables and others")
is_year <- !is.na(label) & grepl("^[0-9]{4}p?$", label)
year_rows <- which(is_year)
if (!length(year_rows)) stop("No year headings found.", call. = FALSE)

# Every year heading is also a national-total row.
year <- rep(NA_integer_, nrow(raw))
for (i in year_rows) {
  year[i] <- as.integer(substr(label[i], 1L, 4L))
}
for (i in seq_len(nrow(raw))[-1L]) {
  if (is.na(year[i])) year[i] <- year[i - 1L]
}

is_province <- !is.na(label) & label %in% region_mapping$region_kr_short
# Catch unrecognized data labels instead of silently dropping their production.
has_total <- !is.na(suppressWarnings(as.numeric(gsub(",", "", raw[[2]], fixed = TRUE))))
bad_labels <- !is.na(year) & has_total & !is_year & !is_province
if (any(bad_labels)) {
  stop("Unrecognized province data rows: ",
       paste(unique(label[bad_labels]), collapse = ", "), call. = FALSE)
}

parse_production <- function(x) {
  out <- suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
  if (anyNA(out) || any(!is.finite(out)) || any(out < 0)) {
    stop("Missing, invalid or negative production value in source.", call. = FALSE)
  }
  out
}

province_rows <- which(is_province)
if (anyNA(year[province_rows])) stop("Province data without year heading.", call. = FALSE)
province_data <- data.frame(
  province = map_region(label[province_rows], from = "region_kr_short",
                        to = "province", mapping = region_mapping),
  year = year[province_rows],
  stringsAsFactors = FALSE
)
national_data <- data.frame(year = year[year_rows])
for (j in seq_along(energy_sources)) {
  province_data[[energy_sources[j]]] <- parse_production(raw[[j + 2L]][province_rows])
  national_data[[energy_sources[j]]] <- parse_production(raw[[j + 2L]][year_rows])
}
if (anyDuplicated(province_data[c("province", "year")]) ||
    anyDuplicated(national_data$year)) stop("Duplicate source rows.", call. = FALSE)

observed_years <- sort(unique(province_data$year))
if (!identical(observed_years, 2011:2024)) {
  stop("Unexpected coverage of regional years; inspect the raw workbook.", call. = FALSE)
}

# The yearbook explicitly includes Sejong in Chungnam before 2014.
# Add a structural zero for the separate model region, retaining Chungnam
# as published. Do not pretend these are reconstructed historical boundaries.
for (yr in observed_years) {
  missing <- setdiff(region_mapping$province, province_data$province[province_data$year == yr])
  if (yr < 2014L && identical(missing, "SJ")) {
    new <- province_data[1L, , drop = FALSE]
    new$province <- "SJ"
    new$year <- yr
    new[energy_sources] <- 0
    province_data <- rbind(province_data, new)
  } else if (length(missing)) {
    stop("Unexpected missing province(s) in ", yr, ": ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
}

# Long-format data: one province x energy source x year per row.
shares <- do.call(rbind, lapply(energy_sources, function(fuel) {
  data.frame(
    province = province_data$province,
    energy_source = fuel,
    year = province_data$year,
    production_ktoe = province_data[[fuel]],
    national_reported_ktoe = national_data[[fuel]][match(province_data$year,
                                                         national_data$year)],
    stringsAsFactors = FALSE
  )
}))
shares$regional_total_ktoe <- ave(shares$production_ktoe,
                                 shares$energy_source, shares$year, FUN = sum)
# When no production is observed, share is undefined mathematically.
# Use zero as a structural placeholder; never allocate positive GCAM
# production with zero-sum shares without resolving the mismatch in L111.
shares$share <- 0
positive <- shares$regional_total_ktoe > 0
shares$share[positive] <- shares$production_ktoe[positive] /
                          shares$regional_total_ktoe[positive]

shares <- shares[c("province", "energy_source", "year", "production_ktoe",
                   "regional_total_ktoe", "national_reported_ktoe", "share")]
shares <- shares[order(shares$year, match(shares$energy_source, energy_sources),
                       match(shares$province, region_mapping$province)), ]
rownames(shares) <- NULL

# Validation: 17 provinces x 5 energy sources x 14 years.
stopifnot(nrow(shares) == 17L * length(energy_sources) * length(observed_years),
          !anyNA(shares), !anyDuplicated(shares[c("province", "energy_source", "year")]),
          all(shares$share >= 0 & shares$share <= 1))
check <- aggregate(share ~ year + energy_source, shares, sum)
totals <- unique(shares[c("year", "energy_source", "regional_total_ktoe",
                          "national_reported_ktoe")])
check <- merge(check, totals, by = c("year", "energy_source"))
stopifnot(nrow(check) == length(energy_sources) * length(observed_years),
          all(abs(check$share - as.numeric(check$regional_total_ktoe > 0)) < 1e-10))

# Significant national/regional discrepancy: retain published regional data
# but flag for review. Other areas and reporting inconsistencies may matter.
check$difference_ktoe <- check$regional_total_ktoe - check$national_reported_ktoe
flag <- abs(check$difference_ktoe) > pmax(1, 0.01 * check$national_reported_ktoe)
if (any(flag)) {
  message("Review national/regional discrepancies (greater than 1 ktoe and 1%):")
  print(check[flag, ], row.names = FALSE)
  warning("Published national totals differ from modeled province sums; inspect diagnostic table.",
          call. = FALSE)
}
if (any(check$regional_total_ktoe == 0 & check$national_reported_ktoe > 0)) {
  warning("Positive national production but no regional production; shares cannot allocate it.",
          call. = FALSE)
}

write_gcam_csv(
  data = shares,
  path = output_file,
  title = "Korea province shares of primary energy production",
  units = "ktoe for production and totals; fraction (0-1) for share",
  source = "2025 Regional Energy Statistical Yearbook, table I-2 Primary Energy Production",
  description = paste(
    "Regional data 2011-2024 (2024 provisional); shares normalized by the modeled province sum.",
    "Sejong is included in Chungnam before 2014; separate Sejong rows are zero.",
    "No oil series; zero national modeled production implies zero shares.",
    "National reported totals may include other areas; 2012 natural gas discrepancy requires review."
  ),
  col_types = "ccinnnn"
)
message("Created: ", output_file, " (", nrow(shares), " rows)")
print(check, row.names = FALSE)
