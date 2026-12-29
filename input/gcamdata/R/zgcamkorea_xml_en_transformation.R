# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_gcamkorea_en_transformation_xml
#'
#' Construct GCAM-Korea XML data structure for \code{en_transformation_KOR.xml}.
#' Preserve the original ModelInterface headers and all 22 legacy L222 inputs.
#' The L222 tables are already Korean; no region or market renaming occurs here.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{en_transformation_KOR.xml}. The corresponding file in the
#' original data system was \code{batch_en_transformation_USA_xml.R} (gcamusa XML).
#' @importFrom dplyr rename
module_gcamkorea_en_transformation_xml <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c("L222.DeleteStubTech_USAen",
             "L222.PassThroughSector_USAen",
             "L222.SubsectorLogit_en_USA",
             "L222.StubTech_en_USA",
             "L222.StubTechCoef_refining_USA",
             "L222.GlobalTechInterp_en_USA",
             "L222.GlobalTechCoef_en_USA",
             "L222.GlobalTechCost_en_USA",
             "L222.GlobalTechShrwt_en_USA",
             "L222.GlobalTechCapture_en_USA",
             "L222.GlobalTechSCurve_en_USA",
             "L222.GlobalTechProfitShutdown_en_USA",
             "L222.Tech_USAen",
             "L222.TechShrwt_USAen",
             "L222.TechInterp_USAen",
             "L222.TechCoef_USAen",
             "L222.Production_USArefining",
             "L222.Supplysector_en_USA",
             "L222.SubsectorShrwtFllt_en_USA",
             "L222.StubTechProd_refining_USA",
             "L222.StubTechMarket_en_USA",
             "L222.CarbonCoef_en_USA"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "en_transformation_KOR.xml"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    L222.DeleteStubTech_USAen <- get_data(all_data, "L222.DeleteStubTech_USAen")
    L222.PassThroughSector_USAen <- get_data(all_data, "L222.PassThroughSector_USAen")
    L222.SubsectorLogit_en_USA <- get_data(all_data, "L222.SubsectorLogit_en_USA")
    L222.StubTech_en_USA <- get_data(all_data, "L222.StubTech_en_USA")
    L222.StubTechCoef_refining_USA <- get_data(all_data, "L222.StubTechCoef_refining_USA")
    L222.GlobalTechInterp_en_USA <- get_data(all_data, "L222.GlobalTechInterp_en_USA")
    L222.GlobalTechCoef_en_USA <- get_data(all_data, "L222.GlobalTechCoef_en_USA")
    L222.GlobalTechCost_en_USA <- get_data(all_data, "L222.GlobalTechCost_en_USA")
    L222.GlobalTechShrwt_en_USA <- get_data(all_data, "L222.GlobalTechShrwt_en_USA")
    L222.GlobalTechCapture_en_USA <- get_data(all_data, "L222.GlobalTechCapture_en_USA")
    L222.GlobalTechSCurve_en_USA <- get_data(all_data, "L222.GlobalTechSCurve_en_USA")
    L222.GlobalTechProfitShutdown_en_USA <- get_data(all_data, "L222.GlobalTechProfitShutdown_en_USA")
    L222.Tech_USAen <- get_data(all_data, "L222.Tech_USAen")
    L222.TechShrwt_USAen <- get_data(all_data, "L222.TechShrwt_USAen")
    L222.TechInterp_USAen <- get_data(all_data, "L222.TechInterp_USAen")
    L222.TechCoef_USAen <- get_data(all_data, "L222.TechCoef_USAen")
    L222.Production_USArefining <- get_data(all_data, "L222.Production_USArefining")
    L222.Supplysector_en_USA <- get_data(all_data, "L222.Supplysector_en_USA")
    L222.SubsectorShrwtFllt_en_USA <- get_data(all_data, "L222.SubsectorShrwtFllt_en_USA")
    L222.StubTechProd_refining_USA <- get_data(all_data, "L222.StubTechProd_refining_USA")
    L222.StubTechMarket_en_USA <- get_data(all_data, "L222.StubTechMarket_en_USA")
    L222.CarbonCoef_en_USA <- get_data(all_data, "L222.CarbonCoef_en_USA")

    # Verify country / province / market assignments without recalibrating.
    if (!exists("gcamkorea.KOR_REGION", inherits = TRUE) ||
        !identical(gcamkorea.KOR_REGION, "South Korea")) {
      stop("Set gcamkorea.KOR_REGION <- 'South Korea' in constants.R.", call. = FALSE)
    }
    country <- gcamkorea.KOR_REGION
    provinces <- unique(as.character(L222.PassThroughSector_USAen$region))
    expected_provinces <- c("BS", "CB", "CN", "DG", "DJ", "GB", "GG", "GJ",
                            "GN", "GW", "IC", "JB", "JJ", "JN", "SJ", "SL", "UL")
    stopifnot(length(provinces) == 17L, !anyNA(provinces),
              setequal(provinces, expected_provinces))
    national_tables <- list(
      L222.DeleteStubTech_USAen, L222.Tech_USAen, L222.TechShrwt_USAen,
      L222.TechInterp_USAen, L222.TechCoef_USAen, L222.Production_USArefining)
    regional_tables <- list(
      L222.PassThroughSector_USAen, L222.SubsectorLogit_en_USA,
      L222.StubTech_en_USA, L222.StubTechCoef_refining_USA,
      L222.Supplysector_en_USA, L222.SubsectorShrwtFllt_en_USA,
      L222.StubTechProd_refining_USA, L222.StubTechMarket_en_USA,
      L222.CarbonCoef_en_USA)
    for (x in national_tables) {
      stopifnot(is.data.frame(x), "region" %in% names(x),
                !anyNA(x$region), all(x$region == country))
    }
    for (x in regional_tables) {
      stopifnot(is.data.frame(x), "region" %in% names(x),
                !anyNA(x$region), all(x$region %in% provinces))
    }
    stopifnot(nrow(L222.DeleteStubTech_USAen) > 0L,
              nrow(L222.Production_USArefining) > 0L,
              nrow(L222.StubTechProd_refining_USA) > 0L,
              all(L222.PassThroughSector_USAen$marginal.revenue.market == country),
              all(L222.TechCoef_USAen$market.name %in% provinces),
              all(L222.StubTechMarket_en_USA$market.name %in%
                    c(country, provinces, "Korea_grid")),
              all(L222.StubTechCoef_refining_USA$market.name %in%
                    c(country, provinces, "Korea_grid")))
    # Both levels encode the same production. Do not add them together.
    national_cal <- L222.Production_USArefining
    local_cal <- L222.StubTechProd_refining_USA
    national_sum <- aggregate(calOutputValue ~ subsector + year, national_cal, sum)
    local_sum <- aggregate(calOutputValue ~ subsector + year, local_cal, sum)
    check <- merge(national_sum, local_sum, by = c("subsector", "year"),
                   all = TRUE, suffixes = c(".national", ".local"))
    stopifnot(nrow(check) > 0L, !anyNA(check),
              all(abs(check$calOutputValue.national - check$calOutputValue.local) <= 1e-8))
    message("KOR refining XML: Korea region/market and calibration checks passed.")

    technology <- year <- NULL # Silence package checks
    # ===================================================
    # Rename tibble columns to match the header information.
    L222.Tech_USAen <- rename(L222.Tech_USAen, pass.through.technology = technology)
    L222.SubsectorShrwtFllt_en_USA <- rename(L222.SubsectorShrwtFllt_en_USA, year.fillout = year)

    # Produce outputs
    refining_xml <- create_xml("en_transformation_KOR.xml") %>%
      add_node_equiv_xml("sector") %>%
      add_node_equiv_xml("technology") %>%
      add_xml_data(L222.DeleteStubTech_USAen, "DeleteStubTech") %>%
      add_xml_data(L222.PassThroughSector_USAen, "PassThroughSector") %>%
      add_logit_tables_xml(L222.SubsectorLogit_en_USA, "SubsectorLogit") %>%
      add_xml_data(L222.StubTech_en_USA, "StubTech") %>%
      add_xml_data(L222.StubTechCoef_refining_USA, "StubTechCoef") %>%
      add_xml_data(L222.GlobalTechInterp_en_USA, "GlobalTechInterp") %>%
      add_xml_data(L222.GlobalTechCoef_en_USA, "GlobalTechCoef") %>%
      add_xml_data(L222.GlobalTechCost_en_USA, "GlobalTechCost") %>%
      add_xml_data(L222.GlobalTechShrwt_en_USA, "GlobalTechShrwt") %>%
      add_xml_data(L222.GlobalTechCapture_en_USA, "GlobalTechCapture") %>%
      add_xml_data(L222.GlobalTechSCurve_en_USA, "GlobalTechSCurve")

    # The upstream global profit-shutdown table is optional. get_data()
    # returns NULL for missing_data(). Do not pass an absent table to XML.
    if (!is.null(L222.GlobalTechProfitShutdown_en_USA) &&
        nrow(L222.GlobalTechProfitShutdown_en_USA) > 0L) {
      refining_xml <- refining_xml %>%
        add_xml_data(L222.GlobalTechProfitShutdown_en_USA, "GlobalTechProfitShutdown")
    }

    refining_xml %>%
      add_xml_data(L222.Tech_USAen, "PassThroughTech") %>%
      add_xml_data(L222.TechInterp_USAen, "TechInterp") %>%
      add_xml_data(L222.TechShrwt_USAen, "TechShrwt") %>%
      add_xml_data(L222.TechCoef_USAen, "TechCoef") %>%
      add_xml_data(L222.Production_USArefining, "Production") %>%
      add_logit_tables_xml(L222.Supplysector_en_USA, "Supplysector") %>%
      add_xml_data(L222.SubsectorShrwtFllt_en_USA, "SubsectorShrwtFllt") %>%
      add_xml_data(L222.StubTechProd_refining_USA, "StubTechProd") %>%
      add_xml_data(L222.StubTechMarket_en_USA, "StubTechMarket") %>%
      add_xml_data(L222.CarbonCoef_en_USA, "CarbonCoef") %>%
      add_precursors("L222.DeleteStubTech_USAen",
                     "L222.PassThroughSector_USAen",
                     "L222.SubsectorLogit_en_USA",
                     "L222.StubTech_en_USA",
                     "L222.StubTechCoef_refining_USA",
                     "L222.GlobalTechInterp_en_USA",
                     "L222.GlobalTechCoef_en_USA",
                     "L222.GlobalTechCost_en_USA",
                     "L222.GlobalTechShrwt_en_USA",
                     "L222.GlobalTechCapture_en_USA",
                     "L222.GlobalTechSCurve_en_USA",
                     "L222.GlobalTechProfitShutdown_en_USA",
                     "L222.Tech_USAen",
                     "L222.TechShrwt_USAen",
                     "L222.TechInterp_USAen",
                     "L222.TechCoef_USAen",
                     "L222.Production_USArefining",
                     "L222.Supplysector_en_USA",
                     "L222.SubsectorShrwtFllt_en_USA",
                     "L222.StubTechProd_refining_USA",
                     "L222.StubTechMarket_en_USA",
                     "L222.CarbonCoef_en_USA") ->
      en_transformation_KOR.xml

    return_data(en_transformation_KOR.xml)
  } else {
    stop("Unknown command")
  }
}
