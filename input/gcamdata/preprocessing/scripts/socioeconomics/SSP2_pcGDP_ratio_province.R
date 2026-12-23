# GCAM-Korea v9.1: annual per-capita GDP growth for all 17 provinces.
# Method 1 (provisional): apply the same Korean national SSP2 growth
# factor to every province. Run from the gcamdata project root.
source("preprocessing/scripts/common/common.R", encoding = "UTF-8")
region_mapping <- load_region_mapping()

ssp_file <- file.path("inst", "extdata", "socioeconomics", "SSP",
                      "SSP_database_2025.csv.gz")
out_file <- file.path(OUTPUT_DIR, "gcamkor_SSP2_pcGDP_ratio_province.csv")

# Match the portion of the original AEO data used by L100 (2030-2050).
# 2029 is needed as a denominator for the first annual growth factor.
source_years <- as.character(seq(2025L, 2050L, by = 5L))
annual_years <- 2029:2050
target_years <- 2030:2050

# 1. Read the bundled SSP database. Select only relevant columns.
stopifnot(file.exists(ssp_file))
ssp_header <- names(read.csv(gzfile(ssp_file), comment.char = "#",
                             check.names = FALSE, nrows = 0))
required <- c("Model", "Scenario", "Region", "Variable", "Unit", source_years)
stopifnot(all(required %in% ssp_header))
classes <- ifelse(ssp_header %in% required, "character", "NULL")
ssp <- read.csv(gzfile(ssp_file), comment.char = "#", check.names = FALSE,
                colClasses = classes, stringsAsFactors = FALSE)
ssp <- ssp[ssp$Region == "South Korea" & ssp$Scenario == "SSP2",
           , drop = FALSE]

# 2. Match the models and variables used by GCAM 9.1's
# zsocio_L100.SSP_database.R (population and GDP).
gdp <- ssp[ssp$Model == "OECD ENV-Growth 2025" &
             ssp$Variable == "GDP|PPP" &
             ssp$Unit == "billion USD_2017/yr", , drop = FALSE]
pop <- ssp[ssp$Model == "IIASA-WiC POP 2025" &
             ssp$Variable == "Population" &
             ssp$Unit == "million", , drop = FALSE]
stopifnot(nrow(gdp) == 1L, nrow(pop) == 1L)

gdp_values <- as.numeric(unlist(gdp[1, source_years], use.names = FALSE))
pop_values <- as.numeric(unlist(pop[1, source_years], use.names = FALSE))
stopifnot(all(is.finite(gdp_values)), all(gdp_values > 0),
          all(is.finite(pop_values)), all(pop_values > 0))

# 3. Interpolate annual GDP and population levels separately.
# billion USD / million persons = thousand USD/person (2017 PPP).
gdp_annual <- approx(as.integer(source_years), gdp_values,
                     xout = annual_years, method = "linear")$y
pop_annual <- approx(as.integer(source_years), pop_values,
                     xout = annual_years, method = "linear")$y
pcGDP <- gdp_annual / pop_annual
pcGDPratio <- pcGDP[-1L] / pcGDP[-length(pcGDP)]
stopifnot(length(pcGDPratio) == length(target_years),
          all(is.finite(pcGDPratio)), all(pcGDPratio > 0))
# The ratio is dimensionless: no currency or price-year conversion here.
# Do not divide by hybrid provincial population; this is national SSP2 growth.

# 4. Repeat the same national growth factors for every mapped province.
output <- data.frame(
  province = rep(region_mapping$province, each = length(target_years)),
  year = rep(target_years, times = nrow(region_mapping)),
  pcGDPratio = rep(pcGDPratio, times = nrow(region_mapping)),
  stringsAsFactors = FALSE
)
stopifnot(nrow(output) == 17L * length(target_years),
          !anyDuplicated(output[c("province", "year")]),
          setequal(output$province, region_mapping$province),
          all(vapply(split(output$pcGDPratio, output$year),
                     function(x) length(unique(x)) == 1L, logical(1))))

# 5. Write the new GCAM-Korea input using the shared metadata writer.
write_gcam_csv(
  data = output,
  path = out_file,
  title = "SSP2 annual per-capita GDP growth factors by province",
  units = "unitless ratio (per-capita GDP in year t / year t-1)",
  source = paste("GCAM SSP_database_2025.csv.gz;",
                 "OECD ENV-Growth 2025 GDP|PPP; IIASA-WiC POP 2025 Population"),
  description = paste("PROVISIONAL: same South Korea national SSP2 growth",
                      "factor applied to all 17 provinces; GDP and population",
                      "levels linearly interpolated to annual resolution.",
                      "Growth factors are not percentages. 2030-2050."),
  col_types = "cin"
)
message("Created ", out_file, " (17 provinces, 2030-2050; ",
        nrow(output), " observations).")
