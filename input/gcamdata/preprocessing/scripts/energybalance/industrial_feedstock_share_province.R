# GCAM-Korea preprocessing: provincial industrial feedstock allocation shares.
# Run from input/gcamdata (project root).
# Shares are proxies, NOT observed industrial feedstock consumption by fuel.
# Source: 2025 Regional Energy Statistical Yearbook, table I-6-2 (ktoe).
# GCAM-USA logic: liquids = petrochemical + construction feed; gas = petchem.
# Korea proxy: naphtha + asphalt for liquids; naphtha for gas and coal.
# Coal follows the USA proxy only provisionally; verify Korean national coal
# feedstock totals in L1322 before using it when national coal is positive.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl first: install.packages('readxl')", call. = FALSE)
}

input_file <- file.path(RAW_DIR, "energybalance", "2025_지역에너지통계연보.xlsx")
output_file <- file.path(OUTPUT_DIR, "gcamkor_industrial_feedstock_share_province.csv")
region_mapping <- load_region_mapping()
observed_years <- 2011:2021
historical_years <- 1971:2021
fuels <- c("refined liquids", "gas", "coal")
tolerance <- 1e-10

# ---- 1. Read source table and identify columns -----------------------------
raw <- readxl::read_excel(input_file, sheet = "Ⅰ-6-2", col_names = FALSE,
                          col_types = "text", .name_repair = "minimal")
normalize_header <- function(x) trimws(sub("[0-9]+$", "", trimws(x)))
header <- which(normalize_header(raw[[2L]]) == "합계" &
                  vapply(seq_len(nrow(raw)), function(i) {
                    all(c("납사", "아스팔트") %in%
                          normalize_header(unlist(raw[i, ], use.names = FALSE)))
                  }, logical(1)))
if (length(header) != 1L) stop("Unexpected header in table I-6-2.", call. = FALSE)
headers <- normalize_header(unlist(raw[header, ], use.names = FALSE))
naphtha_col <- which(headers == "납사")
asphalt_col <- which(headers == "아스팔트")
stopifnot(length(naphtha_col) == 1L, length(asphalt_col) == 1L)

parse_ktoe <- function(x, label) {
  value <- suppressWarnings(as.numeric(gsub(",", "", trimws(x), fixed = TRUE)))
  if (anyNA(value) || any(!is.finite(value)) || any(value < 0)) {
    stop("Invalid, missing or negative value: ", label, call. = FALSE)
  }
  value
}
labels <- trimws(raw[[1L]])
is_year <- !is.na(labels) & grepl("^[0-9]{4}[pP]?$", labels)
year <- rep(NA_integer_, nrow(raw))
current_year <- NA_integer_
for (i in seq_len(nrow(raw))) {
  if (is_year[i]) current_year <- as.integer(substr(labels[i], 1L, 4L))
  year[i] <- current_year
}
selected <- year %in% observed_years
is_province <- !is.na(labels) & labels %in% region_mapping$region_kr_short
pr <- which(selected & is_province)
nat <- which(selected & is_year)
# Unrecognized numeric rows must not silently disappear.
numeric_total <- suppressWarnings(as.numeric(gsub(",", "", trimws(raw[[2L]]), fixed = TRUE)))
unknown <- selected & is.finite(numeric_total) & !is_year & !is_province
if (any(unknown)) stop("Unrecognized regional rows: ",
                       paste(unique(labels[unknown]), collapse = ", "), call. = FALSE)

panel <- data.frame(
  province = map_region(labels[pr], from = "region_kr_short", to = "province",
                        mapping = region_mapping),
  year = year[pr],
  naphtha = parse_ktoe(raw[[naphtha_col]][pr], "provincial naphtha"),
  asphalt = parse_ktoe(raw[[asphalt_col]][pr], "provincial asphalt"),
  stringsAsFactors = FALSE
)
national <- data.frame(year = year[nat],
                       naphtha = parse_ktoe(raw[[naphtha_col]][nat], "national naphtha"),
                       asphalt = parse_ktoe(raw[[asphalt_col]][nat], "national asphalt"))
stopifnot(!anyDuplicated(panel[c("province", "year")]),
          !anyDuplicated(national$year),
          identical(sort(unique(panel$year)), observed_years),
          identical(sort(national$year), observed_years))

# ---- 2. Complete the 17-province panel and audit national totals ------------
# Sejong is absent from this source's provincial breakdown before 2014;
# keep Chungnam as published and insert structural zero rows, as in L101 input.
for (yr in observed_years) {
  missing <- setdiff(region_mapping$province, panel$province[panel$year == yr])
  if (yr < 2014L && identical(missing, "SJ")) {
    panel <- rbind(panel, data.frame(province = "SJ", year = yr,
                                     naphtha = 0, asphalt = 0))
  } else if (length(missing)) {
    stop("Missing province(s) in ", yr, ": ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
}
regional_totals <- aggregate(cbind(naphtha, asphalt) ~ year, panel, sum)
validation_national <- merge(regional_totals, national, by = "year",
                             suffixes = c("_province", "_national"))
validation_national$naphtha_difference <- with(validation_national,
                                              naphtha_province - naphtha_national)
validation_national$asphalt_difference <- with(validation_national,
                                              asphalt_province - asphalt_national)
stopifnot(nrow(panel) == 17L * length(observed_years),
          nrow(validation_national) == length(observed_years),
          all(regional_totals$naphtha > 0), all(regional_totals$asphalt >= 0))
# Published national totals can contain small amounts not assigned to provinces.
# For shares, use the sum of the 17 model provinces, not the national total.
for (product in c("naphtha", "asphalt")) {
  if (any(abs(validation_national[[paste0(product, "_difference")]]) >
          pmax(1, 0.001 * validation_national[[paste0(product, "_national")]]))) {
    stop("Unexpected national/provincial discrepancy for ", product,
         "; inspect validation_national.", call. = FALSE)
  }
}

# ---- 3. Generate fuel-specific allocation shares --------------------------
# Both products are in ktoe; no unit conversion is needed to form shares.
# Gas and coal proxy distributions use naphtha, not observed gas/coal use.
observed_shares <- do.call(rbind, lapply(fuels, function(fuel) {
  proxy <- if (fuel == "refined liquids") panel$naphtha + panel$asphalt else panel$naphtha
  totals <- ave(proxy, panel$year, FUN = sum)
  stopifnot(all(totals > 0))
  data.frame(province = panel$province, fuel = fuel, year = panel$year,
             share = proxy / totals, stringsAsFactors = FALSE)
}))

# Before 2011 no comparable provincial breakdown is available in this sheet.
# Use the 2011 spatial distribution as a historical allocation proxy only.
anchor <- observed_shares[observed_shares$year == min(observed_years), ]
proxy_shares <- do.call(rbind, lapply(setdiff(historical_years, observed_years), function(yr) {
  x <- anchor
  x$year <- as.integer(yr)
  x
}))
feedstock_share <- rbind(proxy_shares, observed_shares)
feedstock_share$year <- as.integer(feedstock_share$year)
feedstock_share <- feedstock_share[order(feedstock_share$year,
                                         match(feedstock_share$fuel, fuels),
                                         match(feedstock_share$province, region_mapping$province)), ]
rownames(feedstock_share) <- NULL

# ---- 4. Validate and write GCAM CSV ---------------------------------------
validation_share <- aggregate(share ~ fuel + year, feedstock_share, sum)
stopifnot(nrow(feedstock_share) == 17L * length(historical_years) * length(fuels),
          identical(sort(unique(feedstock_share$year)), historical_years),
          setequal(feedstock_share$fuel, fuels),
          !anyNA(feedstock_share), all(is.finite(feedstock_share$share)),
          all(feedstock_share$share >= 0 & feedstock_share$share <= 1),
          !anyDuplicated(feedstock_share[c("province", "fuel", "year")]),
          all(table(feedstock_share$fuel, feedstock_share$year) == 17L),
          all(abs(validation_share$share - 1) < tolerance))

write_gcam_csv(
  data = feedstock_share, path = output_file,
  title = "Korea industrial feedstock allocation shares by province and fuel",
  units = "fraction (0-1)",
  source = "2025 Regional Energy Statistical Yearbook, table I-6-2, petroleum product consumption (ktoe)",
  description = paste(
    "Regional petroleum product consumption used as spatial proxy; not measured feedstock quantities.",
    "Refined liquids: naphtha plus asphalt; gas: naphtha; coal: provisional copy of gas shares.",
    "Verify positive national coal feedstock totals before using coal proxy.",
    "2011-2021 use annual reported provincial product consumption; 1971-2010 use 2011 shares.",
    "Sejong structural zero before 2014; Chungnam retained as reported.",
    "Normalized over 17 provinces; national energy totals supplied separately by Original GCAM L1322.",
    "2021 calibration year; post-2021 observations not included."
  ),
  col_types = "ccin"
)

validation_2021 <- feedstock_share[feedstock_share$year == 2021L, ]
validation_2021 <- validation_2021[order(match(validation_2021$fuel, fuels),
                                         -validation_2021$share), ]
print(validation_2021, row.names = FALSE)
message("Maximum raw naphtha discrepancy (ktoe): ",
        max(abs(validation_national$naphtha_difference)))
message("Maximum raw asphalt discrepancy (ktoe): ",
        max(abs(validation_national$asphalt_difference)))
message("Maximum annual fuel share sum discrepancy: ",
        max(abs(validation_share$share - 1)))
message("Created: ", output_file, " (", nrow(feedstock_share), " rows)")
