#' readTRANSIENCE_IndustrialModels
#'
#' Read TRANSIENCE_IndustrialModels
#'
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("TRANSIENCE_IndustrialModels")
#' }
#'
#' @importFrom utils read.csv
#' @importFrom dplyr filter select distinct mutate rename
#' @importFrom tidyr pivot_longer
#' @importFrom quitte as.quitte interpolate_missing_periods
#' @importFrom readxl read_excel
#'
readTRANSIENCE_IndustrialModels <- function() {
  
  FinalEnergyItom <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyITOM")
  
  ITOM_SBS <- toolGetMapping(name = "OPEN_PROM_ITOM_SBS.csv", type = "sectoral", where = "mrprom")
  ITOM_EF <- toolGetMapping(name = "OPEN_PROM_ITOM_EF.csv", type = "sectoral", where = "mrprom")
  ITOM_regions <- toolGetMapping(name = "ITOM_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  
  #----------------------------FinalEnergyItom---------------------------------------
  FinalEnergyItom <- FinalEnergyItom %>%
    tidyr::pivot_longer(
      cols = `2020`:`2050`,
      names_to = "period",
      values_to = "value"
    ) %>%
    mutate(period = as.integer(period)) %>%
    dplyr::rename(ef = Name)
  
  FinalEnergyItom <- as.quitte(FinalEnergyItom) %>% as.magpie()
  
  fuels <- sub(".*\\|", "", getItems(FinalEnergyItom, 3.4))
  
  FinalEnergyItom <- setItems(FinalEnergyItom, fuels, dim = 3.4)
  
  FinalEnergyItom <- collapseDim(FinalEnergyItom, 3.2)
  FinalEnergyItom <- collapseDim(FinalEnergyItom, 3.1)
  
  ITOM_EF <- ITOM_EF %>%
    dplyr::filter(!is.na(ITOM.Energy.Form) & trimws(ITOM.Energy.Form) != "")
  # EF
  FinalEnergyItom <- toolAggregate(FinalEnergyItom, dim = 3.2, rel = ITOM_EF, from = "ITOM.Energy.Form", to = "OPEN.PROM")
  
  PJ_to_Mtoe <- 1 / 41.868
  
  FinalEnergyItom <- FinalEnergyItom * PJ_to_Mtoe
  
  getItems(FinalEnergyItom, 3.1) <- "Mtoe"

  #regions
  FinalEnergyItom <- toolAggregate(FinalEnergyItom, dim = 1, rel = ITOM_regions, from = "Country_ITOM", to = "Country_OPEN_PROM")
  FinalEnergyItom <- add_dimension(FinalEnergyItom, dim = 3.3, add = "variable", nm = "IS")
  
  FinalEnergyItom <- as.quitte(FinalEnergyItom) %>% as.magpie()
  
  IFuelCons2 <- calcOutput(type = "IFuelCons2", aggregate = TRUE, regionmapping = "regionmappingOPDEV5.csv")
  IFuelCons2 <- add_dimension(IFuelCons2, dim = 3.3, add = "unit", nm = "Mtoe")
  names(dimnames(IFuelCons2))[3] <- "variable.ef.unit"
  
  IFuelCons2 <- as.quitte(IFuelCons2) %>% as.magpie()
  
  FinalEnergyItom <- add_columns(FinalEnergyItom, addnm = setdiff(getItems(IFuelCons2,3),getItems(FinalEnergyItom,3)), dim = 3, fill = 0)
  FinalEnergyItom <- add_columns(FinalEnergyItom, addnm = setdiff(getItems(IFuelCons2,1),getItems(FinalEnergyItom,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(FinalEnergyItom)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  FinalEnergyItom <- as.quitte(FinalEnergyItom) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  FinalEnergyItom <- FinalEnergyItom[,2025:max(years_interpolation),]
  
  FinalEnergyItom <- add_dimension(FinalEnergyItom, dim = 3.4, add = "source", nm = "FinalEnergyItom")
  
  ##############################################
  
  CO2EmissionsITOM <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "CO2EmissionsITOM")
  CO2EmissionsITOM <- CO2EmissionsITOM %>%
    tidyr::pivot_longer(
      cols = `2020`:`2050`,
      names_to = "period",
      values_to = "value"
    ) %>%
    mutate(period = as.integer(period)) %>%
    dplyr::rename(variable = Name)  %>% select(-c(Model, Scenario))
  CO2EmissionsITOM <- as.quitte(CO2EmissionsITOM) %>% as.magpie()
  
  CO2EmissionsITOM <- toolAggregate(CO2EmissionsITOM, dim = 1, rel = ITOM_regions, from = "Country_ITOM", to = "Country_OPEN_PROM")
  
  CO2EmissionsITOM <- add_columns(CO2EmissionsITOM, addnm = setdiff(getItems(IFuelCons2,1),getItems(CO2EmissionsITOM,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(CO2EmissionsITOM)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  CO2EmissionsITOM <- as.quitte(CO2EmissionsITOM) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  CO2EmissionsITOM <- CO2EmissionsITOM[,2025:max(years_interpolation),]
  getItems(CO2EmissionsITOM, 3.1) <- "Emissions|CO2|Energy|Demand|Industry|Iron and Steel"
  
  CO2EmissionsITOM <- add_dimension(CO2EmissionsITOM, dim = 3.3, add = "ef", nm = "Iron and Steel")
  CO2EmissionsITOM <- add_dimension(CO2EmissionsITOM, dim = 3.4, add = "source", nm = "CO2EmissionsITOM")
  
  ############################################## Final ########################
  x <- mbind(FinalEnergyItom, CO2EmissionsITOM)
  x[is.na(x)] <- 0
  
  list(x = x,
       weight = NULL,
       description = c(category = "FinalEnergyItom, FinalEnergyForecast",
                       type = "FinalEnergy",
                       filename = "SteelFinalEnergy.xlsx",
                       `Indicative size (MB)` = 0.58,
                       dimensions = "4D",
                       unit = "Mtoe",
                       Confidential = "project"))
}
