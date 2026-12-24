# GCAM-Korea: provisional geographic allocation of fossil resource curves.
# Run from the gcamdata project root after primary_energy_prod_share_province.R.
# Production shares are a proxy, not measured reserves.
# TODO: Replace with resource-specific reserve data for research applications.

source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

reference_year <- 2021L
input_file <- file.path(OUTPUT_DIR, "gcamkor_primary_energy_prod_share_province.csv")
output_file <- file.path(OUTPUT_DIR, "gcamkor_fossil_resource_share_province.csv")

region_mapping <- load_region_mapping()
prod_share <- read.csv(input_file, comment.char = "#", check.names = FALSE,
                       stringsAsFactors = FALSE)
stopifnot(all(c("province", "energy_source", "year", "share") %in% names(prod_share)))

# Use the last GCAM 9.1 calibration year as the reference year.
# No oil production shares are available in the yearbook. For a provisional
# model run ONLY, use natural gas shares as a fallback for both oil subresources.
# This fallback is NOT evidence of oil resource locations or availability.
proxy_map <- data.frame(
  resource = c("coal", "natural gas", "crude oil", "crude oil"),
  subresource = c("coal", "natural gas", "crude oil", "unconventional oil"),
  proxy_energy_source = c("coal", "natural gas", "natural gas", "natural gas"),
  stringsAsFactors = FALSE
)

resource_share <- do.call(rbind, lapply(seq_len(nrow(proxy_map)), function(i) {
  target <- proxy_map[i, ]
  x <- prod_share[prod_share$year == reference_year &
                    prod_share$energy_source == target$proxy_energy_source,
                  c("province", "share"), drop = FALSE]
  if (nrow(x) != nrow(region_mapping) || anyDuplicated(x$province) ||
      !setequal(x$province, region_mapping$province) ||
      anyNA(x$share) || any(!is.finite(x$share)) ||
      any(x$share < 0 | x$share > 1) || abs(sum(x$share) - 1) > 1e-10) {
    stop("Invalid production share for ", target$proxy_energy_source,
         " in ", reference_year, call. = FALSE)
  }
  x <- x[match(region_mapping$province, x$province), ]
  data.frame(
    province = x$province,
    resource = target$resource,
    subresource = target$subresource,
    share = x$share / sum(x$share),
    proxy_energy_source = target$proxy_energy_source,
    reference_year = reference_year,
    stringsAsFactors = FALSE
  )
}))
rownames(resource_share) <- NULL
stopifnot(nrow(resource_share) == 17L * nrow(proxy_map),
          !anyDuplicated(resource_share[c("province", "resource", "subresource")]))
check <- aggregate(share ~ resource + subresource, resource_share, sum)
stopifnot(all(abs(check$share - 1) < 1e-10))

write_gcam_csv(
  resource_share, output_file,
  title = "Provisional Korea province fossil resource allocation shares",
  units = "share: fraction (0-1); reference_year: year",
  source = "gcamkor_primary_energy_prod_share_province.csv; 2025 Regional Energy Statistical Yearbook, table I-2",
  description = paste0(
    "Development-only proxy using ", reference_year,
    " production shares, not measured reserves. Oil has no observed production shares in this source; ",
    "natural gas shares are used provisionally for crude and unconventional oil. ",
    "Apply shares to each national resource grade; reserve.subresource mapping is handled in L111."
  ),
  col_types = "cccnci"
)
print(check, row.names = FALSE)
message("Created: ", output_file, " (", nrow(resource_share), " rows)")
