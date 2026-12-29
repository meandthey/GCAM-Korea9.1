# GCAM-Korea preprocessing: observed provincial electricity fuel inputs, 2021.
# Run from input/gcamdata (project root).
# KEPCO Statistics No. 91: 6. Fuel Consumption by Plants;
# 10. Generation Capacity by Plants (year-end).
# IMPORTANT: table 6 covers KEPCO, five generation subsidiaries and four
# private companies only. Includes CHP fuel (electricity + heat). No national
# scaling, CHP split, LHV/HHV correction or estimation of unreported plants.
# Zeros in the final panel mean no fuel reported for the covered plants,
# NOT necessarily zero actual fuel consumption in that province.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}
input_file <- file.path(RAW_DIR, "electricity", "2021년 한국전력통계(제91호).xlsx")
output_file <- file.path(OUTPUT_DIR, "gcamkor_electricity_fuel_input_province.csv")
if (!file.exists(input_file)) stop("Missing input: ", input_file, call. = FALSE)
region_mapping <- load_region_mapping()
year <- 2021L
million_kcal_to_EJ <- 4.1868e-9
fuels <- c("coal", "refined liquids", "gas")

# Source-specific helpers. Shared region mapping and writer remain in common.R.
normalize <- function(x) gsub("[[:space:]]+", "", as.character(x))
parse_numeric <- function(x) suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
find_sheet <- function(prefix) {
  sheets <- readxl::excel_sheets(input_file)
  hit <- sheets[grepl(paste0("^", prefix, "[.]"), trimws(sheets))]
  if (length(hit) != 1L) stop("Expected one sheet ", prefix, call. = FALSE)
  hit
}
check_close <- function(x, y, message_text, absolute_tolerance = 1e-5) {
  if (length(x) != length(y) || any(!is.finite(x)) || any(!is.finite(y)) ||
      any(abs(x - y) > pmax(absolute_tolerance, 1e-10 * abs(y)))) {
    stop(message_text, call. = FALSE)
  }
}

# 1. Read fuel heat content directly from columns K:N (10^6 kcal),
# rather than multiplying physical fuel quantity by a generic heat value.
# Repeated page headings and subtotals are present in this workbook.
raw_fuel <- readxl::read_excel(input_file, sheet = find_sheet("6"),
                              range = "A1:P140", col_names = FALSE,
                              col_types = "text", .name_repair = "minimal")
if (!any(grepl("'21.1.1", raw_fuel[[1L]], fixed = TRUE), na.rm = TRUE)) {
  stop("Expected 2021 calendar-year fuel statistics.", call. = FALSE)
}
header_rows <- which(grepl("CaloricConsumption", normalize(raw_fuel[[11L]]), fixed = TRUE))
if (!length(header_rows) || !all(grepl("106kcal", normalize(raw_fuel[[11L]][header_rows]), fixed = TRUE))) {
  stop("Unexpected fuel heat content headers or units.", call. = FALSE)
}
expected_headers <- c("석탄", "중유", "경유", "L.N.G", "계")
for (i in header_rows) {
  actual <- vapply(11:15, function(j) normalize(raw_fuel[[j]][i + 1L]), character(1))
  if (!all(mapply(function(a, b) !is.na(a) && startsWith(a, b),
                  actual, expected_headers))) {
    stop("Unexpected fuel column layout at row ", i, call. = FALSE)
  }
}

label <- trimws(raw_fuel[[2L]])
total_numeric <- parse_numeric(raw_fuel[[15L]])
numeric_rows <- which(!is.na(label) & nzchar(label) & is.finite(total_numeric))
is_subtotal <- grepl("계$", normalize(label[numeric_rows]))
rows <- numeric_rows[!is_subtotal]
national_row <- which(normalize(label) == "화력총계")
if (length(national_row) != 1L || length(rows) != 89L) {
  stop("Unexpected count of 2021 plant rows or grand total.", call. = FALSE)
}
if (anyDuplicated(normalize(label[rows]))) stop("Duplicate source plant/unit names.")
extract_heat <- function(idx) {
  z <- vapply(11:15, function(j) parse_numeric(raw_fuel[[j]][idx]), numeric(length(idx)))
  # A one-row vapply simplifies to a vector; preserve a matrix.
  z <- matrix(z, nrow = length(idx), ncol = 5L)
  colnames(z) <- c("coal", "heavy_oil", "diesel", "gas", "total")
  if (anyNA(z) || any(!is.finite(z)) || any(z < 0)) {
    stop("Invalid fuel heat consumption in source rows.", call. = FALSE)
  }
  z
}
heat <- extract_heat(rows)
reported <- extract_heat(national_row)[1L, ]
check_close(rowSums(heat[, 1:4, drop = FALSE]), heat[, "total"],
            "Individual fuel components do not sum to the plant total.")
# The printed diesel grand-total component is lower by 1 million kcal
# than the sum of details. Preserve detail and report the discrepancy.
source_totals <- colSums(heat)
check_close(source_totals, reported, "Material discrepancy with table 6 grand total.",
            absolute_tolerance = 1.01)
print(data.frame(fuel = names(reported),
                 detail_sum_million_kcal = unname(source_totals),
                 reported_million_kcal = unname(reported),
                 difference = unname(source_totals - reported)), row.names = FALSE)

# 2. Build unique plant -> province lookup from table 10.
# Repeated generator rows must NOT multiply the table 6 fuel totals.
raw_cap <- readxl::read_excel(input_file, sheet = find_sheet("10"),
                             range = "A1:G468", col_names = FALSE,
                             col_types = "text", .name_repair = "minimal")
if (!any(grepl("'21.12.31", raw_cap[[1L]], fixed = TRUE), na.rm = TRUE)) {
  stop("Expected end-2021 capacity statistics.", call. = FALSE)
}
if (!any(grepl("지역", raw_cap[[6L]], fixed = TRUE), na.rm = TRUE)) {
  stop("Missing province header in table 10.", call. = FALSE)
}
cap_value <- parse_numeric(raw_cap[[3L]])
cap_name <- normalize(raw_cap[[2L]])
cap_region <- trimws(raw_cap[[6L]])
cap_company <- normalize(raw_cap[[1L]])
cap_rows <- which(!is.na(cap_region) & nzchar(cap_region) &
                    !is.na(cap_name) & nzchar(cap_name) & is.finite(cap_value))
if (!length(cap_rows) || any(cap_value[cap_rows] < 0)) {
  stop("No valid plant capacity rows or negative capacity.")
}
capacity <- data.frame(plant = cap_name[cap_rows],
                       company = cap_company[cap_rows],
                       province = map_region(cap_region[cap_rows],
                                             from = "region_kr_short", to = "province",
                                             mapping = region_mapping),
                       capacity_kW = cap_value[cap_rows],
                       stringsAsFactors = FALSE)
lookup <- split(capacity$province, capacity$plant)
lookup <- lapply(lookup, unique)

# 3. Explicit 2021 exceptions to plant-name matching.
# Only four names need manual reconciliation. Use existing province mapping.
# Honam #1/#2 retired at end-2021, so do not appear in year-end capacity:
# KEPCO EWP retirement notice, 2021-12-28:
# https://www.alioplus.go.kr/news/newsDetail.do?brdSeq=16574
# Anyang old C/C and replacement CHP are in the same province;
# KPX construction status / Anyang city notice:
# https://www.anyang.go.kr/main/selectBbsNttView.do?bbsNo=1344&key=259&nttNo=298966
# The other two aliases refer to table 10 Jeju LNG C/C and Sejong CHP.
aliases <- c("호남" = "전남",
             "제주LNG" = "제주",
             "세종천연가스발전소" = "세종",
             "안양C/C" = "경기")
alias_province <- map_region(unname(aliases), from = "region_kr_short",
                             to = "province", mapping = region_mapping)
names(alias_province) <- names(aliases)

# 4. KEPCO island diesel generation is only reported as one aggregate in
# table 6. Allocate it to the provinces containing KEPCO island plants
# using end-2021 capacity (proxy, not observed provincial fuel use).
islands <- capacity[capacity$company == "한국전력", , drop = FALSE]
island_capacity <- aggregate(capacity_kW ~ province, islands, sum)
if (nrow(island_capacity) != 8L || any(island_capacity$capacity_kW <= 0)) {
  stop("Unexpected 2021 island plant coverage.", call. = FALSE)
}
check_close(sum(island_capacity$capacity_kW), 96810,
            "Unexpected total KEPCO island capacity.")
island_capacity$share <- island_capacity$capacity_kW / sum(island_capacity$capacity_kW)
check_close(sum(island_capacity$share), 1, "Island capacity shares do not sum to 1.")

# 5. Map every non-subtotal row exactly once; island aggregate is distributed
# across eight regions with shares adding to one. Unknown/ambiguous names stop.
plant_keys <- normalize(label[rows])
base_keys <- sub("#[0-9]+$", "", plant_keys)
island_key <- normalize("한전 도서내연(D/P)")
if (sum(plant_keys == island_key) != 1L) stop("Unexpected island aggregate count.")
allocated <- lapply(seq_along(rows), function(i) {
  key <- plant_keys[i]
  base <- base_keys[i]
  if (key == island_key) {
    province <- island_capacity$province
    share <- island_capacity$share
    method <- "island_capacity_share"
  } else if (base %in% names(alias_province)) {
    province <- unname(alias_province[base])
    share <- 1
    method <- "documented_alias"
  } else {
    candidates <- lookup[[key]]
    if (is.null(candidates)) candidates <- lookup[[base]]
    if (length(candidates) != 1L) {
      stop("Unmatched or ambiguous plant: ", label[rows[i]], call. = FALSE)
    }
    province <- candidates
    share <- 1
    method <- "table10_plant_match"
  }
  data.frame(source_row = rows[i], plant = label[rows[i]], province = province,
             allocation_method = method, share = share,
             coal = heat[i, "coal"] * share,
             heavy_oil = heat[i, "heavy_oil"] * share,
             diesel = heat[i, "diesel"] * share,
             gas = heat[i, "gas"] * share,
             stringsAsFactors = FALSE)
})
fuel_allocation_audit <- do.call(rbind, allocated)
weights <- aggregate(share ~ source_row, fuel_allocation_audit, sum)
stopifnot(nrow(weights) == length(rows))
check_close(weights$share, rep(1, nrow(weights)), "Plant allocation shares do not sum to one.")
check_close(colSums(fuel_allocation_audit[, c("coal", "heavy_oil", "diesel", "gas")]),
            source_totals[1:4], "Regional mapping failed to preserve source fuel totals.")

# 6. Aggregate by province and actual fuel consumed, not generation technology.
# Coal includes coal consumed by covered plants. Oil includes startup diesel
# at coal plants: do not interpret this column as fuel for oil generators alone.
fuel_allocation_audit[["refined liquids"]] <-
  fuel_allocation_audit$heavy_oil + fuel_allocation_audit$diesel
observed <- do.call(rbind, lapply(fuels, function(f) {
  data.frame(province = fuel_allocation_audit$province, fuel = f,
             year = year, value = fuel_allocation_audit[[f]],
             stringsAsFactors = FALSE)
}))
observed <- aggregate(value ~ province + fuel + year, observed, sum)
panel <- expand.grid(province = region_mapping$province, fuel = fuels,
                     year = year, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
fuel_input <- merge(panel, observed, by = c("province", "fuel", "year"), all.x = TRUE)
# Structural zeros refer to the covered sample only; unreported provinces
# must not be assumed to have no thermal fuel consumption in calibration.
fuel_input$value[is.na(fuel_input$value)] <- 0
fuel_input <- fuel_input[order(match(fuel_input$province, region_mapping$province),
                               match(fuel_input$fuel, fuels)), ]
rownames(fuel_input) <- NULL
fuel_input$year <- as.integer(fuel_input$year)
fuel_input$value <- fuel_input$value * million_kcal_to_EJ
stopifnot(nrow(fuel_input) == 17L * length(fuels), !anyNA(fuel_input),
          !anyDuplicated(fuel_input[c("province", "fuel", "year")]),
          all(is.finite(fuel_input$value)), all(fuel_input$value >= 0))
expected_EJ <- c(source_totals["coal"],
                 source_totals["heavy_oil"] + source_totals["diesel"],
                 source_totals["gas"]) * million_kcal_to_EJ
actual_EJ <- vapply(fuels, function(f) sum(fuel_input$value[fuel_input$fuel == f]), numeric(1))
check_close(actual_EJ, expected_EJ, "Final fuel totals changed during conversion.", 1e-10)

write_gcam_csv(
  data = fuel_input, path = output_file,
  title = "Korea observed thermal plant fuel consumption by province and fuel",
  units = "EJ",
  source = "KEPCO Statistics of Electric Power in Korea No. 91 (2021), tables 6 and 10",
  description = paste(
    "Partial coverage: KEPCO, five generation subsidiaries and four private companies only.",
    "2021 fuel heat consumption converted from million kcal (1 = 4.1868e-9 EJ); reported calorific basis.",
    "Actual fuel, not generation technology: coal; heavy oil plus diesel as refined liquids; LNG as gas.",
    "Includes combined heat and power fuel; no electricity/heat split, no HHV/LHV adjustment.",
    "Plant details retained; aggregate rows excluded; four documented name/location exceptions.",
    "KEPCO island diesel aggregate allocated by provincial island capacity in table 10.",
    "Zero means no reported fuel in covered plants, not necessarily zero actual use.",
    "No scaling to national all-plant totals; not a complete calibrated electricity energy balance."
  ),
  col_types = "ccin"
)
message("Created: ", output_file, " (", nrow(fuel_input), " rows)")
message("Covered plant/unit records: ", length(rows), "; one island aggregate allocated.")
print(table(fuel_allocation_audit$allocation_method))
print(aggregate(value ~ fuel, fuel_input, sum), row.names = FALSE)
message("WARNING: Partial coverage and CHP fuel included. Reconcile against national GCAM",
        " fuel input and sector definition before L123 calibration.")
