# GCAM-Korea preprocessing: provincial biodiesel allocation shares.
# Run from input/gcamdata (project root).
#
# Source: 2023 Renewable Energy Supply Statistics, table 3.7.3 (2021).
# The source reports regional annual production capacity in kL/year.
# These figures must NOT be interpreted as actual plant locations.
# The 2024 edition (table 3.10) explicitly documents diesel vehicle
# registration shares as the basis for redistributing regional capacity
# and production. The 2021 regional capacity and production shares also
# coincide; the 2021 table itself does not establish facility locations.
#
# Development assumption: use the 2021 provincial shares as a fixed proxy
# for all historical GCAM 9.1 years (1971-2021). No absolute historical
# capacity or regional production is estimated in this preprocessing.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}

input_file <- file.path(RAW_DIR, "energybalance",
                        "2023년 신재생에너지 보급통계.xlsx")
output_file <- file.path(OUTPUT_DIR, "gcamkor_biodiesel_share_province.csv")
source_sheet <- "3.7.3 보급용량(지역별_발전 외-신규)_2021"
reference_year <- 2021L
historical_years <- 1971:2021

region_mapping <- load_region_mapping()

# ---- 1. Read and verify source layout -------------------------------------

# B5:T13 includes the Korean region labels, national total and 17 provinces.
# B13 is the biodiesel row, C13 is the national total, D13:T13 are provinces.
# Explicit ranges preserve blank cells/merged header layout.
raw <- readxl::read_excel(input_file, sheet = source_sheet,
                          range = "B5:T13", col_names = FALSE,
                          col_types = "text", .name_repair = "minimal")

if (nrow(raw) != 9L || ncol(raw) != 19L) {
  stop("Unexpected biodiesel data dimensions.", call. = FALSE)
}

header <- trimws(as.character(unlist(raw[1L, 2:19], use.names = FALSE)))
label <- trimws(as.character(raw[[1L]][9L]))

if (!identical(header[1L], "전국") ||
    !identical(label, "바이오디젤(㎘/년)") ||
    anyNA(header) || anyDuplicated(header) ||
    !setequal(header[-1L], region_mapping$region_kr_short)) {
  stop("Unexpected biodiesel row or region headers. Check source sheet and range.",
       call. = FALSE)
}

# Confirm the published footnote: biodiesel refers to the full reference
# year's production capacity, not newly installed capacity.
note <- readxl::read_excel(input_file, sheet = source_sheet,
                           range = "A31:A31", col_names = FALSE,
                           col_types = "text", .name_repair = "minimal")
if (nrow(note) != 1L || is.na(note[[1L]][1L]) ||
    !grepl("해당연도 기준 생산능력", note[[1L]][1L], fixed = TRUE)) {
  stop("Could not confirm biodiesel production-capacity footnote.", call. = FALSE)
}

# ---- 2. Map regions and calculate the 2021 proxy ---------------------------

capacity_text <- unlist(raw[9L, 2:19], use.names = FALSE)
capacity <- suppressWarnings(as.numeric(gsub(",", "", trimws(capacity_text),
                                              fixed = TRUE)))
if (anyNA(capacity) || any(!is.finite(capacity)) || any(capacity < 0)) {
  stop("Invalid or missing biodiesel source capacity.", call. = FALSE)
}

national_capacity <- capacity[1L]
regional_capacity <- capacity[-1L]
tolerance <- 1e-6
if (national_capacity <= 0 ||
    abs(sum(regional_capacity) - national_capacity) > tolerance) {
  stop("Regional capacities do not sum to source national total.", call. = FALSE)
}
# Guard against selecting a different edition, year or capacity row.
if (abs(national_capacity - 1259230) > tolerance) {
  stop("Expected 2021 published total of 1,259,230 kL/year.", call. = FALSE)
}

validation_2021 <- data.frame(
  province = map_region(header[-1L], from = "region_kr_short",
                        to = "province", mapping = region_mapping),
  year = reference_year,
  capacity = regional_capacity,
  share = regional_capacity / sum(regional_capacity),
  stringsAsFactors = FALSE
)
validation_2021 <- validation_2021[
  match(region_mapping$province, validation_2021$province), ]
rownames(validation_2021) <- NULL

stopifnot(nrow(validation_2021) == 17L,
          !anyNA(validation_2021),
          !anyDuplicated(validation_2021$province),
          setequal(validation_2021$province, region_mapping$province),
          abs(sum(validation_2021$share) - 1) < 1e-10)

# ---- 3. Repeat 2021 share for the historical years -------------------------

# Match the oil refining share schema: province, year, share.
# No data beyond the calibration year are needed for L122.
biodiesel_share <- data.frame(
  province = rep(validation_2021$province, times = length(historical_years)),
  year = rep(as.integer(historical_years), each = nrow(validation_2021)),
  share = rep(validation_2021$share, times = length(historical_years)),
  stringsAsFactors = FALSE
)

validation_share <- aggregate(share ~ year, data = biodiesel_share, FUN = sum)
stopifnot(nrow(biodiesel_share) == 17L * length(historical_years),
          identical(sort(unique(biodiesel_share$year)), historical_years),
          !anyNA(biodiesel_share),
          all(is.finite(biodiesel_share$share)),
          all(biodiesel_share$share >= 0 & biodiesel_share$share <= 1),
          !anyDuplicated(biodiesel_share[c("province", "year")]),
          all(table(biodiesel_share$year) == 17L),
          all(abs(validation_share$share - 1) < 1e-10))

# ---- 4. Write the GCAM input with documented spatial assumption -----------

write_gcam_csv(
  data = biodiesel_share, path = output_file,
  title = "Provisional Korea biodiesel spatial allocation shares by province",
  units = "fraction (0-1)",
  source = paste(
    "2023 Renewable Energy Supply Statistics, table 3.7.3 (2021), kL/year;",
    "2024 Renewable Energy Supply Statistics (2025 publication), table 3.10 (methodology note)"
  ),
  description = paste(
    "Development-stage spatial proxy, not measured production facility locations.",
    "The 2024 methodology explicitly reallocates biodiesel capacity and production by",
    "diesel vehicle registration shares; 2021 reported capacity shares coincide with",
    "energy production shares. The 2021 source capacity total is 1259230 kL/year.",
    "Apply fixed 2021 provincial shares to national GCAM biodiesel input and output",
    "in every historical year 1971-2021. No absolute historic capacity extrapolation.",
    "Replace with actual facility-location shares for spatial emissions analysis."
  ),
  col_types = "cin"
)

print(validation_2021[order(-validation_2021$share), ], row.names = FALSE)
message("2021 national biodiesel capacity (kL/year): ", national_capacity)
message("2021 regional capacity discrepancy: ",
        abs(sum(regional_capacity) - national_capacity))
message("Maximum annual share sum discrepancy: ",
        max(abs(validation_share$share - 1)))
message("Created: ", output_file, " (", nrow(biodiesel_share), " rows)")
