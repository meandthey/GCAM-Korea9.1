# GCAM-Korea: KOSIS medium provincial population + long-run SSP2 growth.
# Run from the gcamdata project root.
source("preprocessing/scripts/common/common.R", encoding = "UTF-8")
region_mapping <- load_region_mapping()

raw_file <- file.path(RAW_DIR, "socioeconomics", "KOSIS_Population_future.csv")
ssp_file <- file.path("inst", "extdata", "socioeconomics", "SSP",
                      "SSP_database_2025.csv.gz")
out_file <- file.path(OUTPUT_DIR, "gcamkor_SSP2_pop_province.csv")
kosis_years <- as.character(2020:2052)
future_years <- 2053:2100

# 1. Extract medium scenario, both sexes and all ages.
# Uploaded KOSIS CSV uses CP949 and six comment metadata lines.
raw <- read.csv(raw_file, fileEncoding = "CP949", comment.char = "#",
                check.names = FALSE, colClasses = "character",
                na.strings = c("-", "", "NA"), stringsAsFactors = FALSE)
stopifnot(all(c("시나리오별(1)", "시도별(1)", "성별(1)", "연령별(1)",
                kosis_years) %in% names(raw)))
names(raw)[1:4] <- c("scenario_kr", "region_kr", "sex", "age")
raw <- raw[grepl("^중위 추계", raw$scenario_kr) &
             raw$sex == "계" & raw$age == "계" &
             !raw$region_kr %in% c("전국", "계"), , drop = FALSE]
stopifnot(nrow(raw) == 17L, !anyDuplicated(raw$region_kr),
          setequal(raw$region_kr, region_mapping$region_kr))
province <- map_region(raw$region_kr, from = "region_kr", to = "province",
                       mapping = region_mapping)
pop <- matrix(as.numeric(gsub(",", "", as.character(
                 as.matrix(raw[, kosis_years, drop = FALSE])), fixed = TRUE)),
              nrow = nrow(raw), dimnames = list(province, kosis_years))
stopifnot(all(is.finite(pop)), all(pop > 0), all(pop == round(pop)))

# 2. Extract the national SSP2 population projection from the same GCAM
# database/model used in zsocio_L100.SSP_database.R.
# Read only the identifier and 2050-2100 year columns to save memory.
ssp_header <- names(read.csv(gzfile(ssp_file), comment.char = "#",
                             check.names = FALSE, nrows = 0))
ssp_years <- as.character(seq(2050, 2100, by = 5))
required <- c("Model", "Scenario", "Region", "Variable", "Unit", ssp_years)
stopifnot(all(required %in% ssp_header))
classes <- ifelse(ssp_header %in% required, "character", "NULL")
ssp <- read.csv(gzfile(ssp_file), comment.char = "#", check.names = FALSE,
                colClasses = classes, stringsAsFactors = FALSE)
national <- ssp[ssp$Model == "IIASA-WiC POP 2025" &
                  ssp$Scenario == "SSP2" & ssp$Region == "South Korea" &
                  ssp$Variable == "Population", , drop = FALSE]
stopifnot(nrow(national) == 1L, national$Unit == "million")
national_values <- as.numeric(unlist(national[1, ssp_years], use.names = FALSE))
stopifnot(all(is.finite(national_values)), all(national_values > 0))

# 3. Bridge 2052 to 2100. Preserve KOSIS 2052 level and province shares.
# Use ratios (unitless), not absolute national SSP2 levels.
# Annual population is linearly interpolated between 5-year SSP points.
annual_ssp <- approx(x = as.integer(ssp_years), y = national_values,
                     xout = c(2052L, future_years))$y
ratio <- annual_ssp[-1] / annual_ssp[1]
extended <- round(outer(pop[, "2052"], ratio))
dimnames(extended) <- list(province, as.character(future_years))
values <- cbind(pop, extended)
output_years <- as.character(2020:2100)
values <- values[region_mapping$province, output_years, drop = FALSE]
stopifnot(nrow(values) == 17L, ncol(values) == 81L,
          all(is.finite(values)), all(values > 0),
          all(values == round(values)), all(values <= .Machine$integer.max))

# 4. GCAM input. Use province terminology, with SSP=2 as the model scenario
# label; this is a KOSIS-medium/SSP2-growth hybrid, not a pure SSP2 projection.
# No artificial US FIPS codes are needed.
output <- data.frame(
  province = rownames(values),
  province_name = map_region(rownames(values), from = "province",
                             to = "province_name", mapping = region_mapping),
  SSP = rep(2L, nrow(values)),
  values, check.names = FALSE, stringsAsFactors = FALSE
)
output[output_years] <- lapply(output[output_years], as.integer)
stopifnot(identical(names(output),
                    c("province", "province_name", "SSP", output_years)))
write_gcam_csv(
  data = output,
  path = out_file,
  title = "Provincial population projections: KOSIS medium and SSP2 growth",
  units = "persons",
  source = paste("KOSIS DT_1BPB001 (KOSIS_Population_future.csv;",
                 "accessed 2026-12-23); GCAM SSP_database_2025, IIASA-WiC POP 2025"),
  description = paste("Hybrid scenario: KOSIS medium 2020-2052;",
                      "2053-2100 uses national SSP2 growth from the 2052 KOSIS anchor;",
                      "fixed 2052 province shares, not absolute SSP2 totals."),
  col_types = paste0("cci", strrep("i", length(output_years)))
)
message("Created ", out_file, " (17 provinces, 2020-2100; hybrid SSP2).")
