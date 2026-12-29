# GCAM-Korea preprocessing: provincial oil refining capacity shares.
# Run from the input/gcamdata project root.
# Input: annual refinery capacity by company, 1993-2025, 1,000 bpsd.
# Output: regional capacity shares (not observed throughput or energy).
#
# SK's source column includes Incheon from 2008 onward.
# 2008-2013: 840 Ulsan + 275 Incheon.
# 2014: 840 Ulsan + 325 Incheon (325 inferred from source total).
# 2015-2025: 840 Ulsan + 375 Incheon.
# Sources for split: SK annual report (2008 merger, 2013 split),
# S-OIL 2022-02-07 KRX securities filing (840 / 275 [375 incl. CFU]).
# https://kind.krx.co.kr/external/2022/02/07/000845/20220207002370/10002.htm
# https://www.sk-inc.com/resources/download/ir/businessReports/2024/Annual_Report%282025.03.18%29.pdf
# Preserve the capacity definition and total in the supplied raw file.
# Some companies' reported capacities include condensate refining.
# 1971-1992: use 1993 shares provisionally; these are NOT observed data.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

input_file <- file.path(RAW_DIR, "energybalance", "정제능력(정유사별).csv")
output_file <- file.path(OUTPUT_DIR, "gcamkor_oil_refining_share_province.csv")
region_mapping <- load_region_mapping()

# ---- 1. Read and validate the source ---------------------------------------

raw <- read.csv(input_file, fileEncoding = "UTF-8-BOM",
                comment.char = "#",
                check.names = FALSE, colClasses = "character",
                stringsAsFactors = FALSE)

# Tolerate extra UTF-8 BOMs and spacing in the source header.
# R's Unicode escape is used explicitly for a possible residual BOM.
names(raw) <- trimws(gsub(intToUtf8(0xFEFF), "", names(raw), fixed = TRUE))
names(raw) <- gsub("[[:space:]]+", "", names(raw))

required <- c("연도", "SK", "GS-Caltex", "인천정유", "HD현대", "S-Oil", "합계")
if (anyDuplicated(names(raw)) || !setequal(names(raw), required)) {
  stop("Unexpected refinery capacity columns: ",
       paste(names(raw), collapse = ", "), call. = FALSE)
}
raw <- raw[required]

parse_numeric <- function(x, label) {
  x <- suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
  if (anyNA(x) || any(!is.finite(x)) || any(x < 0)) {
    stop("Invalid or missing values: ", label, call. = FALSE)
  }
  x
}

for (column in required) raw[[column]] <- parse_numeric(raw[[column]], column)

if (any(raw[["연도"]] != floor(raw[["연도"]])) ||
    anyDuplicated(raw[["연도"]]) ||
    !identical(sort(as.integer(raw[["연도"]])), 1993:2025)) {
  stop("Expected one row per year from 1993 to 2025. Review the SK split before extending.",
       call. = FALSE)
}
raw <- raw[order(raw[["연도"]]), ]
years <- as.integer(raw[["연도"]])
national_capacity <- raw[["합계"]]
company_total <- rowSums(raw[c("SK", "GS-Caltex", "인천정유", "HD현대", "S-Oil")])
tolerance <- 1e-8
if (any(national_capacity <= 0) ||
    any(abs(company_total - national_capacity) > tolerance)) {
  stop("Company capacities do not sum to published national totals.", call. = FALSE)
}

# ---- 2. Reconstruct SK refinery locations ---------------------------------

# The original Incheon column is independent through 2007.
# After 2007 the capacities are included in the SK company total.
before_merger <- years <= 2007L
incheon_from_sk <- ifelse(before_merger, 0,
                         ifelse(years <= 2013L, 275,
                                ifelse(years == 2014L, 325, 375)))
expected_sk_combined <- ifelse(years <= 2013L, 1115,
                               ifelse(years == 2014L, 1165, 1215))

if (any(raw[["인천정유"]][!before_merger] != 0) ||
    any(abs(raw[["SK"]][!before_merger] -
            expected_sk_combined[!before_merger]) > tolerance)) {
  stop("Unexpected SK/Incheon reporting pattern: review the historical split.",
       call. = FALSE)
}

sk_ulsan <- raw[["SK"]] - incheon_from_sk
incheon <- raw[["인천정유"]] + incheon_from_sk
if (any(sk_ulsan < 0) || any(incheon < 0)) {
  stop("Negative reconstructed refinery capacity.", call. = FALSE)
}

# ---- 3. Map physical refinery locations to GCAM-Korea provinces ------------

# These five series are specific to this input, not general region aliases.
# common.R handles the Korean region-name -> province-code mapping.
plant_capacity <- data.frame(
  year = rep(years, times = 5L),
  region_kr_short = rep(c("울산", "인천", "전남", "충남", "울산"),
                        each = length(years)),
  capacity = c(sk_ulsan, incheon, raw[["GS-Caltex"]],
               raw[["HD현대"]], raw[["S-Oil"]]),
  stringsAsFactors = FALSE
)
plant_capacity$province <- map_region(
  plant_capacity$region_kr_short,
  from = "region_kr_short", to = "province", mapping = region_mapping
)

province_capacity <- aggregate(capacity ~ province + year,
                                data = plant_capacity, FUN = sum)

# Build all 17 provinces for every source year; other provinces have zero
# capacity in this covered refinery-company dataset.
panel <- expand.grid(province = region_mapping$province, year = years,
                      KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
panel <- merge(panel, province_capacity, by = c("province", "year"),
               all.x = TRUE, sort = FALSE)
panel$capacity[is.na(panel$capacity)] <- 0

validation_capacity <- aggregate(capacity ~ year, data = panel, FUN = sum)
validation_capacity$national_capacity <- national_capacity[
  match(validation_capacity$year, years)]
validation_capacity$difference <- validation_capacity$capacity -
  validation_capacity$national_capacity
stopifnot(!anyNA(validation_capacity),
          all(abs(validation_capacity$difference) < tolerance))

# ---- 4. Calculate shares; extend historical allocation proxy ---------------

panel$share <- panel$capacity / national_capacity[match(panel$year, years)]
oil_refining_share <- panel[c("province", "year", "share")]

# Use the earliest available regional capacity profile (1993) to allocate
# national GCAM totals prior to 1993. No absolute capacity is extrapolated.
anchor <- oil_refining_share[oil_refining_share$year == 1993L, ]
proxy <- do.call(rbind, lapply(1971:1992, function(yr) {
  x <- anchor
  x$year <- as.integer(yr)
  x
}))
oil_refining_share <- rbind(proxy, oil_refining_share)
oil_refining_share$year <- as.integer(oil_refining_share$year)
oil_refining_share <- oil_refining_share[
  order(oil_refining_share$year,
        match(oil_refining_share$province, region_mapping$province)), ]
rownames(oil_refining_share) <- NULL

# ---- 5. Validate and write GCAM CSV ----------------------------------------

validation_share <- aggregate(share ~ year, data = oil_refining_share, FUN = sum)
stopifnot(nrow(oil_refining_share) == 17L * length(1971:2025),
          identical(sort(unique(oil_refining_share$year)), 1971:2025),
          !anyNA(oil_refining_share),
          all(is.finite(oil_refining_share$share)),
          all(oil_refining_share$share >= 0 & oil_refining_share$share <= 1),
          !anyDuplicated(oil_refining_share[c("province", "year")]),
          all(table(oil_refining_share$year) == 17L),
          all(abs(validation_share$share - 1) < 1e-10))

write_gcam_csv(
  data = oil_refining_share, path = output_file,
  title = "Korea oil refining capacity shares by province and year",
  units = "fraction (0-1)",
  source = paste(
    "Petronet, Refining Capacity by Company (1993-2025);",
    "https://www.petronet.co.kr/v4/sub.jsp;",
    "SK annual report 2024; S-OIL KRX filing 2022-02-07"
  ),
  description = paste(
    "Capacity shares, not actual crude throughput.",
    "SK and Incheon reported separately through 2007;",
    "2008-2013 SK split into Ulsan 840 and Incheon 275;",
    "2014 split 840 and inferred 325; 2015-2025 split 840 and 375.",
    "Reported capacity definition includes condensate for some companies;",
    "published national totals preserved, no absolute capacity extrapolation.",
    "1971-1992 use 1993 shares as provisional allocation proxy.",
    "1993-2025 use annual source capacity with documented SK regional split.",
    "2021 is the model calibration year; 2022-2025 retained as source data only.",
    "Other provinces have zero capacity in this covered dataset."
  ),
  col_types = "cin"

)

# Console audit: annual sum and refinery capacity by province in 2021.
validation_2021 <- panel[panel$year == 2021L,
                         c("province", "year", "capacity", "share")]
validation_2021 <- validation_2021[order(-validation_2021$share), ]
print(validation_2021, row.names = FALSE)
message("Maximum national capacity discrepancy (1000 bpsd): ",
        max(abs(validation_capacity$difference)))
message("Maximum share sum discrepancy: ", max(abs(validation_share$share - 1)))
message("Created: ", output_file, " (", nrow(oil_refining_share), " rows)")
