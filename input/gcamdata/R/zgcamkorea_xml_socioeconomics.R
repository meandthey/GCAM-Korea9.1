# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

#' module_gcamkorea_socioeconomics_xml
#'
#' Construct the GCAM-Korea XML data structure for \code{socioeconomics_KOR.xml}.
#' Legacy L201 input names and ModelInterface headers remain unchanged.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{socioeconomics_KOR.xml}. The corresponding file in the
#' original data system was \code{batch_socioeconomics_USA.xml} (gcamusa XML).
module_gcamkorea_socioeconomics_xml <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c("L201.Pop_GCAMUSA",
             "L201.GDP_GCAMUSA",
             "L201.Pop_national_updated_USA",
             "L201.GDP_national_updated_USA",
             "L201.DeleteNestedCESMacro_USA",
             "L201.LaborMaterials_UnlimitRsrc_USA",
             "L201.LaborMaterials_UnlimitRsrcPrice_USA",
             "L201.DeleteRsrc_USA",
             "L201.BasePriceIgnoreRegion_USA",
             "L201.CapResource_USA",
             "L201.CapResourcePrice_USA",
             "L201.CapitalLink_USA"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "socioeconomics_KOR.xml"))
  } else if(command == driver.MAKE) {

    ignore.region <- NULL  # silence package check notes

    all_data <- list(...)[[1]]

    # Load required inputs
    L201.Pop_GCAMUSA <- get_data(all_data, "L201.Pop_GCAMUSA")
    L201.GDP_GCAMUSA <- get_data(all_data, "L201.GDP_GCAMUSA")
    L201.Pop_national_updated_USA <- get_data(all_data, "L201.Pop_national_updated_USA")
    L201.GDP_national_updated_USA <- get_data(all_data, "L201.GDP_national_updated_USA")
    L201.DeleteNestedCESMacro_USA <- get_data(all_data, "L201.DeleteNestedCESMacro_USA")
    L201.LaborMaterials_UnlimitRsrc_USA <- get_data(all_data, "L201.LaborMaterials_UnlimitRsrc_USA")
    L201.LaborMaterials_UnlimitRsrcPrice_USA <- get_data(all_data, "L201.LaborMaterials_UnlimitRsrcPrice_USA")
    L201.DeleteRsrc_USA <- get_data(all_data, "L201.DeleteRsrc_USA")
    L201.BasePriceIgnoreRegion_USA <- get_data(all_data, "L201.BasePriceIgnoreRegion_USA") %>%
      mutate(dummy = ignore.region)
    L201.CapResource_USA <- get_data(all_data, "L201.CapResource_USA")
    L201.CapResourcePrice_USA <- get_data(all_data, "L201.CapResourcePrice_USA")
    L201.CapitalLink_USA <- get_data(all_data, "L201.CapitalLink_USA")

    # ===================================================

    # Preserve original XML table order and ModelInterface schema.
    # The L201 inputs contain Korean region names and values.
    # Produce outputs
    create_xml("socioeconomics_KOR.xml") %>%
      add_xml_data(L201.Pop_national_updated_USA, "Pop") %>%
      add_xml_data(L201.GDP_national_updated_USA, "GDP") %>%
      add_xml_data(L201.DeleteRsrc_USA, "DeleteRsrc") %>%
      add_xml_data(L201.DeleteNestedCESMacro_USA, "DeleteNestedCESMacro") %>%
      add_xml_data(L201.Pop_GCAMUSA, "Pop") %>%
      add_xml_data(L201.GDP_GCAMUSA, "GDP") %>%
      add_xml_data(L201.LaborMaterials_UnlimitRsrc_USA, "UnlimitRsrc") %>%
      add_xml_data(L201.LaborMaterials_UnlimitRsrcPrice_USA, "UnlimitRsrcPrice") %>%
      add_xml_data(L201.BasePriceIgnoreRegion_USA, "BasePriceIgnoreRegion") %>%
      add_xml_data(L201.CapResource_USA, "UnlimitRsrc") %>%
      add_xml_data(L201.CapResourcePrice_USA, "UnlimitRsrcPrice") %>%
      add_xml_data(L201.CapitalLink_USA, "GHGConstrLink") %>%
      add_precursors("L201.Pop_GCAMUSA",
                     "L201.GDP_GCAMUSA",
                     "L201.Pop_national_updated_USA",
                     "L201.GDP_national_updated_USA",
                     "L201.DeleteNestedCESMacro_USA",
                     "L201.LaborMaterials_UnlimitRsrc_USA",
                     "L201.LaborMaterials_UnlimitRsrcPrice_USA",
                     "L201.DeleteRsrc_USA",
                     "L201.BasePriceIgnoreRegion_USA",
                     "L201.CapResource_USA",
                     "L201.CapResourcePrice_USA",
                     "L201.CapitalLink_USA") ->
      socioeconomics_KOR.xml

    return_data(socioeconomics_KOR.xml)
  } else {
    stop("Unknown command")
  }
}
