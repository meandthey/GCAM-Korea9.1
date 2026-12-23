# GCAM-Korea v9.1: preprocess KOSIS regional real GRDP to GCAM input.
# Run from the gcamdata project root.
# In RStudio: source("preprocessing/scripts/socioeconomics/KOR_GRDP_85_23_15KRW_province.R",
#                    encoding = "UTF-8")
# Historical boundary reconstruction and 2023 are PROVISIONAL test data.

# ---- Shared preprocessing settings and region mapping ----------------------
source("preprocessing/scripts/common/common.R", encoding = "UTF-8")
region_mapping <- load_region_mapping()

raw_file <- file.path(RAW_DIR, "socioeconomics", "KOSIS_GRDP.csv")
out_file <- file.path(OUTPUT_DIR, "gcamkor_KOR_GRDP_85_23_15KRW_province.csv")

# 1. Read the KOSIS GRDP source.
stopifnot(file.exists(raw_file))
# Uploaded CSV uses CP949; switch to UTF-8-BOM if re-exported as UTF-8.
raw <- read.csv(raw_file, fileEncoding = "CP949", comment.char = "#",
                check.names = FALSE, colClasses = "character",
                na.strings = c("-", "", "NA"), stringsAsFactors = FALSE)
stopifnot(ncol(raw) == 40L)
# KOSIS has two header rows. The second contains the price-type label.
stopifnot(all(unlist(raw[1, 3:ncol(raw)], use.names = FALSE) == "실질"))
raw <- raw[-1, , drop = FALSE]
names(raw)[1:2] <- c("region_kr", "activity")
names(raw)[3:ncol(raw)] <- sub("^([0-9]{4}).*$", "\\1",
                              names(raw)[3:ncol(raw)])
years_obs <- as.character(1985:2022)
stopifnot(identical(names(raw)[3:ncol(raw)], years_obs))
raw <- raw[raw$activity == "지역내총생산(시장가격)", , drop = FALSE]
raw <- raw[raw$region_kr != "전국", , drop = FALSE]
stopifnot(nrow(raw) == 17L, !anyDuplicated(raw$region_kr),
          setequal(raw$region_kr, region_mapping$region_kr))

# 2. Make annual numeric values, retaining missing observations as NA.
obs <- as.matrix(raw[, years_obs, drop = FALSE])
values <- matrix(as.numeric(gsub(",", "", obs, fixed = TRUE)),
                 nrow = nrow(raw), dimnames = list(raw$region_kr, years_obs))
# Expected missing values in this version of KOSIS data.
expected_na <- matrix(FALSE, nrow = 17, ncol = length(years_obs),
                      dimnames = dimnames(values))
expected_na["광주광역시", as.character(1985:1986)] <- TRUE
expected_na["대전광역시", as.character(1985:1988)] <- TRUE
expected_na["울산광역시", as.character(1985:1997)] <- TRUE
expected_na["세종특별자치시", as.character(1985:2012)] <- TRUE
stopifnot(all(is.na(values) == expected_na), all(values[!is.na(values)] > 0))

# 3. TEMPORARY boundary harmonization for pipeline development.
# Split the historical parent region GRDP using the child's share of
# child + parent in the first year with both observations.
# This avoids simply adding child GRDP on top of historical parent GRDP.
# Chain-volume GRDP is not theoretically additive; this is only a proxy.
# Sejong is assigned entirely to Chungnam for this temporary allocation
# (some territory also came from Chungbuk; refine before research use).
parents <- c("광주광역시" = "전라남도", "대전광역시" = "충청남도",
             "울산광역시" = "경상남도", "세종특별자치시" = "충청남도")
observed_values <- values
before <- colSums(values, na.rm = TRUE)
for (child in names(parents)) {
  parent <- unname(parents[child])
  missing_years <- is.na(values[child, ])
  first <- which(!missing_years)[1]
  # Use the original observed pair, not values altered by other splits.
  child_obs <- observed_values[child, first]
  parent_obs <- observed_values[parent, first]
  share <- child_obs / (child_obs + parent_obs)
  allocation <- values[parent, missing_years] * share
  values[child, missing_years] <- allocation
  values[parent, missing_years] <- values[parent, missing_years] - allocation
}
stopifnot(!anyNA(values), isTRUE(all.equal(before, colSums(values),
                                          tolerance = 1e-10)))

# 4. TEMPORARY 2023: zero real growth (carry forward 2022).
values <- cbind(values, "2023" = values[, "2022"])
area <- map_region(rownames(values), from = "region_kr",
                   to = "province_name", mapping = region_mapping)
output <- data.frame(Area = area, values, check.names = FALSE,
                     stringsAsFactors = FALSE)

# 5. Validate the output. load_region_mapping() already checked the province
# code/name pairs against the legacy GCAM-USA states_subregions.csv.
# Keep the existing BEA-style Area column for compatibility with L100.
stopifnot(!anyDuplicated(output$Area),
          setequal(output$Area, region_mapping$province_name))
output <- output[match(region_mapping$province_name, output$Area), , drop = FALSE]
stopifnot(nrow(output) == 17L, ncol(output) == 40L,
          identical(names(output), c("Area", as.character(1985:2023))),
          all(is.finite(as.matrix(output[, -1]))),
          all(as.matrix(output[, -1]) > 0))

# 6. Use the shared GCAM CSV writer (defined in common.R).
# GRDP columns are numeric, not integer, because provisional allocations
# can have fractional values in million KRW.
write_gcam_csv(
  data = output,
  path = out_file,
  title = "Real gross regional domestic product by province",
  units = "Million 2015 KRW",
  source = "KOSIS DT_1C81 (accessed 2026-12-23; source file KOSIS_GRDP.csv)",
  description = paste("PROVISIONAL; pre-creation regions reconstructed via parent shares;",
                      "2023 equals 2022. Not for research use."),
  col_types = paste0("c", strrep("n", ncol(output) - 1L))
)
message("Created ", out_file, " (", nrow(output), " regions, ",
        ncol(output) - 1L, " years; provisional historical and 2023 values).")
