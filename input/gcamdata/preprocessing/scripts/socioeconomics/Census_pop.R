# GCAM-Korea v9.1: provincial historical population.
# Run from the gcamdata root.
# Output uses a distinct GCAM-Korea input identifier; legacy state column retained.
source("preprocessing/scripts/common/common.R", encoding = "UTF-8")
region_mapping <- load_region_mapping()

raw_file <- file.path(RAW_DIR, "socioeconomics", "KOSIS_Population.csv")
# Optional: authenticated old GCAM-Korea population input (not USA).
legacy_file <- file.path(RAW_DIR, "socioeconomics", "Census_pop_KOR_legacy.csv")
un_file <- file.path("inst", "extdata", "socioeconomics", "POP", "UN_popTot.csv")
out_file <- file.path(OUTPUT_DIR, "gcamkor_Census_pop.csv")

target_years <- as.character(1970:2023)
kosis_years <- as.character(2009:2023)
early_years <- as.character(1970:2008)

# 1. Read KOSIS CP949 data; remove the second header (measure label).
raw <- read.csv(raw_file, fileEncoding = "CP949", comment.char = "#",
                check.names = FALSE, colClasses = "character",
                na.strings = c("-", "", "NA"), stringsAsFactors = FALSE)
stopifnot(nrow(raw) >= 18L, names(raw)[1] == "시·도별(1)",
          all(kosis_years %in% names(raw)),
          all(unlist(raw[1, kosis_years, drop = FALSE],
                     use.names = FALSE) == "총인구 (명)"))
raw <- raw[-1, , drop = FALSE]
names(raw)[1] <- "region_kr_short"
raw <- raw[!raw$region_kr_short %in% c("전국", "계"), , drop = FALSE]
raw$region_kr_short <- trimws(raw$region_kr_short)
stopifnot(nrow(raw) == 17L, !anyDuplicated(raw$region_kr_short),
          setequal(raw$region_kr_short, region_mapping$region_kr_short))

# 2. Map abbreviated Korean region labels to the new province codes.
province <- map_region(raw$region_kr_short, from = "region_kr_short",
                       to = "province", mapping = region_mapping)
parse_population <- function(x) {
  as.numeric(gsub(",", "", as.character(x), fixed = TRUE))
}
pop <- matrix(parse_population(as.matrix(raw[, kosis_years, drop = FALSE])),
              nrow = nrow(raw), dimnames = list(province, kosis_years))
# Only Sejong 2009-2011 should be missing in this source.
sejong <- map_region("세종", from = "region_kr_short", to = "province",
                     mapping = region_mapping)
chungnam <- map_region("충남", from = "region_kr_short", to = "province",
                       mapping = region_mapping)
missing <- matrix(FALSE, nrow = nrow(pop), ncol = ncol(pop),
                  dimnames = dimnames(pop))
missing[sejong, as.character(2009:2011)] <- TRUE
stopifnot(all(is.na(pop) == missing),
          all(pop[!is.na(pop)] > 0),
          all(pop[!is.na(pop)] == round(pop[!is.na(pop)])))

# 3. PROVISIONAL historical boundary harmonization for Sejong.
# Reallocate from Chungnam using Sejong's 2012 share of the combined pair.
# This preserves regional sums without double-counting. Part of Sejong also
# came from Chungbuk; improve the allocation before research use.
sejong_years <- as.character(2009:2011)
pair_share <- pop[sejong, "2012"] / (pop[sejong, "2012"] + pop[chungnam, "2012"])
before <- colSums(pop, na.rm = TRUE)
allocation <- round(pop[chungnam, sejong_years] * pair_share)
pop[sejong, sejong_years] <- allocation
pop[chungnam, sejong_years] <- pop[chungnam, sejong_years] - allocation
stopifnot(!anyNA(pop), all(colSums(pop) == before))

# 4. Supply 1970-2008. Prefer independently supplied GCAM-Korea 5.3 history.
if (file.exists(legacy_file)) {
  legacy <- read.csv(legacy_file, comment.char = "#", check.names = FALSE,
                     colClasses = "character", stringsAsFactors = FALSE,
                     fileEncoding = "UTF-8-BOM")
  key <- if ("province" %in% names(legacy)) "province" else "state"
  if (!key %in% names(legacy) || !all(early_years %in% names(legacy)) ||
      nrow(legacy) != 17L || anyDuplicated(legacy[[key]]) ||
      !setequal(legacy[[key]], province)) {
    stop("Legacy file must be Korean, contain exactly the 17 mapped province ",
         "codes and all annual columns 1970-2008. Do not use USA Census_pop.")
  }
  early <- matrix(parse_population(as.matrix(legacy[, early_years, drop = FALSE])),
                  nrow = nrow(legacy), dimnames = list(legacy[[key]], early_years))
  early <- early[province, , drop = FALSE]
  early_source <- "GCAM-Korea legacy population (1970-2008; user-supplied)"
  early_method <- "1970-2008 from supplied legacy data; check source and boundary consistency."
} else {
  # Pipeline-only fallback: use actual Korean national UN population changes
  # to scale the reconstructed 2009 KOSIS provincial population backward.
  # 2009 province shares are held fixed; estimates are not observed province data.
  un <- read.csv(un_file, comment.char = "#", stringsAsFactors = FALSE)
  un <- un[un$Country == "KOR" & un$Sex == "M+F" &
             un$Scenario == "Estimates" & un$Year %in% 1970:2009, ]
  stopifnot(nrow(un) == 40L, !anyDuplicated(un$Year),
            all(is.finite(un$Value)), all(un$Value > 0),
            setequal(un$Year, 1970:2009))
  national <- setNames(un$Value, as.character(un$Year))
  # Use growth ratios (both numerator and denominator in thousands).
  scale <- national[early_years] / national["2009"]
  early <- round(outer(pop[, "2009"], scale))
  dimnames(early) <- list(province, early_years)
  early_source <- "GCAM bundled UN_popTot.csv; KOR estimates"
  early_method <- paste("PROVISIONAL 1970-2008: fixed reconstructed 2009",
                        "provincial shares scaled by UN national population ratios; not observed.")
  message("Using provisional 1970-2008 population backcast (no Korean legacy file).")
}
stopifnot(all(is.finite(early)), all(early > 0), all(early == round(early)))

# 5. Return exact original GCAM-USA schema (state, 1970,...,2023).
# Only the legacy GCAM output uses 'state'; internal variables use 'province'.
values <- cbind(early, pop)
values <- values[region_mapping$province, target_years, drop = FALSE]
stopifnot(nrow(values) == 17L, ncol(values) == 54L,
          all(is.finite(values)), all(values > 0),
          all(values == round(values)), all(values <= .Machine$integer.max))
output <- data.frame(state = rownames(values), values,
                     check.names = FALSE, stringsAsFactors = FALSE)
output[target_years] <- lapply(output[target_years], as.integer)
stopifnot(identical(names(output), c("state", target_years)),
          identical(output$state, region_mapping$province))

# 6. Common CSV writer: auto-creates 1 character + 54 integer column types.
write_gcam_csv(output, out_file,
               title = "Population by province",
               units = "persons",
               source = paste("KOSIS_Population.csv (2009-2023);", early_source),
               description = paste(early_method,
                 "PROVISIONAL Sejong 2009-2011 reallocated from Chungnam.",
                 "2024-2025 excluded for legacy GCAM input compatibility."),
               col_types = paste0("c", strrep("i", length(target_years))))
message("Created ", out_file, " (17 provinces, 1970-2023, persons).")
