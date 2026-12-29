# GCAM-Korea preprocessing: provincial cement allocation shares.
# Run from input/gcamdata (project root).
# Source: Mining and Manufacturing Survey, table 5, division C23,
# Value of Shipments (Total), million won, establishments with 10+ workers.
# Like GCAM-Korea 5.3, C23 shipments are used as a spatial proxy; the data
# include other non-metallic mineral products, not just cement/clinker.
# Source year is not stated in the supplied workbook. Set source_year only
# after confirming the actual survey reference year from the publication.
# Apply the fixed source profile to GCAM historical years 1971-2021, not
# historical observations. National quantities come from Original GCAM L1321.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}

input_file <- file.path(RAW_DIR, "energybalance",
  "5. 산업중분류 및 시도별 출하액, 생산액, 부가가치 및 주요생산비(10인 이상).xlsx")
output_file <- file.path(OUTPUT_DIR, "gcamkor_cement_share_province.csv")
source_sheet <- "5"
source_year <- NA_integer_ # Set to confirmed survey reference year, e.g. 2021L.
historical_years <- 1971:2021
region_mapping <- load_region_mapping()

# ---- 1. Read source table and identify the C23 rows ------------------------

# Limit input to code, industry/province name, and total shipments (A:C).
# Explicit range retains the Excel row layout, including the top blank row.
raw <- readxl::read_excel(input_file, sheet = source_sheet,
                          range = "A1:C648", col_names = FALSE,
                          col_types = "text", .name_repair = "minimal")
compact <- function(x) gsub("[[:space:]]+", "", trimws(x))
if (ncol(raw) != 3L || compact(raw[[3L]][5L]) != "출하액" ||
    compact(raw[[3L]][7L]) != "합계") {
  stop("Unexpected source header; expected total value of shipments in column C.",
       call. = FALSE)
}

code <- toupper(compact(raw[[1L]]))
industry <- compact(raw[[2L]])
c23_row <- which(code == "C23" & industry == "비금속광물제품제조업")
if (length(c23_row) != 1L) {
  stop("Expected exactly one C23 national industry row.", call. = FALSE)
}
# This table has one national row followed by the 17 provincial rows.
province_rows <- c23_row + seq_len(nrow(region_mapping))
if (max(province_rows) >= nrow(raw)) {
  stop("Incomplete C23 block.", call. = FALSE)
}
# A blank separator precedes the next industry division.
next_codes <- code[seq.int(max(province_rows) + 1L, nrow(raw))]
next_codes <- next_codes[!is.na(next_codes) & nzchar(next_codes)]
if (!length(next_codes) || next_codes[1L] != "C24") {
  stop("Unexpected C23 block layout; inspect the source before continuing.",
       call. = FALSE)
}
province_labels <- industry[province_rows]
if (anyNA(province_labels) || anyDuplicated(province_labels) ||
    !setequal(province_labels, region_mapping$region_kr_short)) {
  stop("C23 must contain exactly the 17 known province labels.", call. = FALSE)
}

parse_shipments <- function(x, label) {
  value <- suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
  # Do not silently convert confidential X, '-' or missing values to zero.
  if (anyNA(value) || any(!is.finite(value)) || any(value < 0)) {
    stop("Missing, suppressed, negative or invalid shipment data: ", label,
         call. = FALSE)
  }
  value
}
national_shipments <- parse_shipments(raw[[3L]][c23_row], "C23 national")
regional_shipments <- parse_shipments(raw[[3L]][province_rows], "C23 province")
if (national_shipments <= 0 || abs(sum(regional_shipments) - national_shipments) > 1e-6) {
  stop("C23 provincial shipments do not sum to the reported national total.",
       call. = FALSE)
}

# ---- 2. Map regions and calculate the fixed spatial allocation ------------

validation_source <- data.frame(
  province = map_region(province_labels, from = "region_kr_short", to = "province",
                        mapping = region_mapping),
  shipments = regional_shipments,
  share = regional_shipments / sum(regional_shipments),
  stringsAsFactors = FALSE
)
validation_source <- validation_source[
  match(region_mapping$province, validation_source$province), ]
rownames(validation_source) <- NULL
stopifnot(nrow(validation_source) == 17L, !anyNA(validation_source),
          !anyDuplicated(validation_source$province),
          setequal(validation_source$province, region_mapping$province),
          abs(sum(validation_source$share) - 1) < 1e-10)

# ---- 3. Extend fixed profile to historical allocation years ---------------

# Match existing Korea refinery/biodiesel share schema, province/year/share.
# These years label the model allocation, not independent yearly observations.
cement_share <- data.frame(
  province = rep(validation_source$province, times = length(historical_years)),
  year = rep(as.integer(historical_years), each = nrow(validation_source)),
  share = rep(validation_source$share, times = length(historical_years)),
  stringsAsFactors = FALSE
)
validation_share <- aggregate(share ~ year, data = cement_share, FUN = sum)
stopifnot(nrow(cement_share) == 17L * length(historical_years),
          identical(sort(unique(cement_share$year)), historical_years),
          !anyNA(cement_share),
          all(is.finite(cement_share$share)),
          all(cement_share$share >= 0 & cement_share$share <= 1),
          !anyDuplicated(cement_share[c("province", "year")]),
          all(table(cement_share$year) == 17L),
          all(abs(validation_share$share - 1) < 1e-10))

# ---- 4. Document the proxy and write GCAM CSV -----------------------------

stopifnot(length(source_year) == 1L,
          is.na(source_year) || (is.numeric(source_year) &&
                                  source_year == as.integer(source_year)))
source_year_note <- if (is.na(source_year)) {
  "Survey reference year not stated in supplied workbook; verify from original publication."
} else {
  paste0("Survey reference year: ", source_year, ".")
}
write_gcam_csv(
  data = cement_share, path = output_file,
  title = "Korea cement allocation shares by province using C23 shipments",
  units = "fraction (0-1)",
  source = paste("Statistics Korea, Mining and Manufacturing Survey, table 5,",
                 "C23, total value of shipments, million won, establishments with 10 or more workers.",
                 source_year_note),
  description = paste(
    "C23 non-metallic mineral product shipments used as a proxy following GCAM-Korea 5.3.",
    "C23 includes cement, concrete, glass and other mineral products; shares do not identify actual cement or clinker production locations.",
    "One fixed source distribution repeated for 1971-2021 allocation years; no historical shipments or production are extrapolated.",
    "2021 is the GCAM calibration year, not necessarily the survey year.",
    "National production and energy inputs will be supplied by Original GCAM L1321; national IO coefficients remain unchanged."
  ),
  col_types = "cin"
)

# Console audit: source amounts and allocation shares, not physical production.
print(validation_source[order(-validation_source$share), ], row.names = FALSE)
message("Survey reference year: ", if (is.na(source_year)) "unconfirmed" else source_year)
message("National C23 shipments (million won): ", national_shipments)
message("National shipment discrepancy (million won): ",
        abs(sum(regional_shipments) - national_shipments))
message("Maximum annual share sum discrepancy: ", max(abs(validation_share$share - 1)))
message("Created: ", output_file, " (", nrow(cement_share), " rows)")
