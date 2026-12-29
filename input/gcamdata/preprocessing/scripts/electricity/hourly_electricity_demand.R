# GCAM-Korea preprocessing: national hourly electricity demand.
# Run from input/gcamdata (project root).
# Source: KPX hourly national electricity demand (2021), data.go.kr/15065266.
# Source unit: MWh per hour, generation-end demand, mainland + Jeju.
# The source is provisional demand-forecast data, not final sales.
# Retain original date/hour convention (1..24, Korea local time).
# No regional allocation, calibration, interpolation or load segmentation.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

input_file <- file.path(RAW_DIR, "electricity",
                        "한국전력거래소_시간별 전국 전력수요량_20211231.csv")
output_file <- file.path(OUTPUT_DIR, "gcamkor_hourly_electricity_demand.csv")
target_year <- 2021L
grid <- "Korea_grid"

if (!file.exists(input_file)) {
  stop("Missing KPX demand file: ", input_file, call. = FALSE)
}

# National demand is assigned to the single grid, not to the 17 provinces.
# Ensure the local model's grid definition still matches this assumption.
states <- read.csv(GCAM_REGION_FILE, comment.char = "#",
                   colClasses = "character", check.names = FALSE,
                   stringsAsFactors = FALSE)
if (!"grid_region" %in% names(states) ||
    anyNA(states$grid_region) ||
    !identical(unique(trimws(states$grid_region)), grid)) {
  stop("states_subregions.csv must define one Korea_grid for this script.",
       call. = FALSE)
}

# The uploaded CSV is CP949 with a leading user-added # source line.
# Detect leading metadata without trying to interpret it as column names.
# Support files saved as either UTF-8 or CP949 (original encoding).
raw_lines <- readLines(input_file, warn = FALSE, encoding = "unknown")
utf8_lines <- iconv(raw_lines, from = "UTF-8", to = "UTF-8", sub = NA)
if (anyNA(utf8_lines)) {
  decoded <- iconv(raw_lines, from = "CP949", to = "UTF-8", sub = NA)
} else {
  decoded <- utf8_lines
}
if (!length(decoded) || anyNA(decoded)) {
  stop("Cannot decode KPX file as UTF-8 or CP949.", call. = FALSE)
}
decoded[1L] <- sub("^\ufeff", "", decoded[1L])
# Only leading metadata and blank lines are skipped.
is_content <- nzchar(trimws(decoded)) & !startsWith(trimws(decoded), "#")
first <- which(is_content)[1L]
if (is.na(first)) stop("No CSV header in KPX input.", call. = FALSE)
csv_text <- paste(decoded[seq.int(first, length(decoded))], collapse = "\n")
wide <- read.csv(text = csv_text, header = TRUE, check.names = FALSE,
                 colClasses = "character", comment.char = "",
                 stringsAsFactors = FALSE, fill = FALSE,
                 na.strings = c("", "NA"))
expected_cols <- c("날짜", paste0(1:24, "시"))
if (!identical(trimws(names(wide)), expected_cols)) {
  stop("Unexpected columns: expected 날짜 and 1시..24시.", call. = FALSE)
}
names(wide) <- expected_cols

# Confirm one row per calendar day, all dates in 2021.
date_text <- trimws(wide[["날짜"]])
dates <- as.Date(date_text, format = "%Y-%m-%d")
expected_dates <- seq(as.Date(paste0(target_year, "-01-01")),
                      as.Date(paste0(target_year, "-12-31")), by = "day")
if (anyNA(dates) || anyDuplicated(dates) ||
    !identical(format(dates, "%Y-%m-%d"), date_text) ||
    !identical(sort(dates), expected_dates)) {
  stop("Missing, duplicate, invalid or out-of-year dates.", call. = FALSE)
}

# Convert each hourly column explicitly; do not silently fill NAs.
demand_matrix <- vapply(expected_cols[-1L], function(col) {
  x <- suppressWarnings(as.numeric(gsub(",", "", trimws(wide[[col]]), fixed = TRUE)))
  if (anyNA(x) || any(!is.finite(x)) || any(x < 0)) {
    stop("Missing, invalid or negative hourly demand in ", col, call. = FALSE)
  }
  x
}, numeric(nrow(wide)))
stopifnot(ncol(demand_matrix) == 24L)

# Wide -> long, preserving the source date and hour 1..24.
# Use character dates because common.R GCAM writer uses character column types.
demand <- data.frame(
  grid_region = grid,
  date = rep(format(dates, "%Y-%m-%d"), each = 24L),
  hour = rep(seq_len(24L), times = nrow(wide)),
  demand = as.vector(t(demand_matrix)),
  stringsAsFactors = FALSE
)
demand <- demand[order(demand$date, demand$hour), ]
rownames(demand) <- NULL
stopifnot(nrow(demand) == 8760L,
          !anyNA(demand), all(is.finite(demand$demand)),
          all(demand$demand >= 0),
          !anyDuplicated(demand[c("grid_region", "date", "hour")]),
          all(table(demand$date) == 24L),
          identical(demand$date, rep(format(expected_dates, "%Y-%m-%d"), each = 24L)),
          identical(demand$hour, rep(seq_len(24L), times = length(expected_dates))))
if (!isTRUE(all.equal(sum(demand$demand), sum(demand_matrix), tolerance = 1e-12))) {
  stop("Demand changed during reshaping.", call. = FALSE)
}

write_gcam_csv(
  data = demand, path = output_file,
  title = "Korea hourly national electricity demand by grid region in 2021",
  units = "MWh",
  source = "Korea Power Exchange, hourly national electricity demand 20211231, https://www.data.go.kr/data/15065266/fileData.do",
  description = paste(
    "Generation-end demand including mainland and Jeju; provisional KPX demand-forecast data.",
    "365 dates and 24 hours per date in 2021; Korea local time; original date/hour labels 1-24 retained.",
    "One-hour energy in MWh; numerical value equals average power in MW over that hour.",
    "All observations assigned to Korea_grid; no regional disaggregation, interpolation,",
    "national scaling or load segment classification."
  ),
  col_types = "ccin"
)

# Diagnostics for RStudio console. Hourly maximum is not an instantaneous peak.
peak <- demand[which.max(demand$demand), ]
minimum <- demand[which.min(demand$demand), ]
validation_hourly_demand <- data.frame(
  rows = nrow(demand), days = length(unique(demand$date)),
  start_date = min(demand$date), end_date = max(demand$date),
  missing = sum(is.na(demand$demand)),
  negative = sum(demand$demand < 0),
  duplicates = sum(duplicated(demand[c("grid_region", "date", "hour")])),
  annual_TWh = sum(demand$demand) / 1e6,
  annual_EJ = sum(demand$demand) * 3.6e-9,
  average_GW = mean(demand$demand) / 1000,
  max_hourly_GW = peak$demand / 1000,
  min_hourly_GW = minimum$demand / 1000
)
message("Created: ", output_file)
print(validation_hourly_demand, row.names = FALSE)
message("Maximum hourly demand: ", peak$date, " / hour ", peak$hour)
message("Minimum hourly demand: ", minimum$date, " / hour ", minimum$hour)
