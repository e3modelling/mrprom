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
  
  FinalEnergyForecast <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyForecast")
  FinalEnergyItom <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyITOM")
  
  ITOM_SBS <- toolGetMapping(name = "OPEN_PROM_ITOM_SBS.csv", type = "sectoral", where = "mrprom")
  ITOM_EF <- toolGetMapping(name = "OPEN_PROM_ITOM_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_EF <- toolGetMapping(name = "OPEN_PROM_FORECAST_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_SBS <- toolGetMapping(name = "OPEN_PROM_FORECAST_SBS.csv", type = "sectoral", where = "mrprom")
  FORECAST_regions <- toolGetMapping(name = "FORECAST_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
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
  
  #----------------------------FinalEnergyForecast---------------------------------------
  FinalEnergyForecast <- FinalEnergyForecast %>%
    tidyr::pivot_longer(
      cols = `2025`:`2050`,
      names_to = "period",
      values_to = "value"
    ) %>%
    mutate(period = as.integer(period)) %>%
    dplyr::rename(ef = variable)
  
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>% as.magpie()
  
  fuels <- sub(".*\\|", "", getItems(FinalEnergyForecast, 3.4))
  
  FinalEnergyForecast <- setItems(FinalEnergyForecast, fuels, dim = 3.4)
  
  FinalEnergyForecast <- collapseDim(FinalEnergyForecast, 3.2)
  FinalEnergyForecast <- collapseDim(FinalEnergyForecast, 3.1)
  
  FORECAST_EF <- FORECAST_EF %>%
    dplyr::filter(!is.na(FORECAST.Energy.Form) & trimws(FORECAST.Energy.Form) != "")
  FORECAST_EF <- FORECAST_EF %>%
    filter(`FORECAST.Energy.Form` %in% getItems(FinalEnergyForecast, 3.2))
  
  # EF
  FinalEnergyForecast <- toolAggregate(FinalEnergyForecast, dim = 3.2, rel = FORECAST_EF, from = "FORECAST.Energy.Form", to = "OPEN.PROM")
  
  PJ_to_Mtoe <- 1 / 41.868
  
  FinalEnergyForecast <- FinalEnergyForecast * PJ_to_Mtoe
  
  getItems(FinalEnergyForecast, 3.1) <- "Mtoe"
  
  #regions
  FORECAST_regions <- FORECAST_regions %>%
    filter(!is.na(OPEN.PROM.regions) & OPEN.PROM.regions != "")
  
  FORECAST_regions <- FORECAST_regions %>%
    filter(!(`FORECAST.regions` %in% c("NO", "CH", "CY", "DK", "EE", "IE", "LV", "LT")))
  
  FinalEnergyForecast <- toolAggregate(FinalEnergyForecast[FORECAST_regions[["FORECAST.regions"]],,], dim = 1, rel = FORECAST_regions, from = "FORECAST.regions", to = "OPEN.PROM.regions")
  
  FinalEnergyForecast <- add_dimension(FinalEnergyForecast, dim = 3.3, add = "variable", nm = "IS")
  
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>% as.magpie()
  
  FinalEnergyForecast <- add_columns(FinalEnergyForecast, addnm = setdiff(getItems(IFuelCons2,3),getItems(FinalEnergyForecast,3)), dim = 3, fill = 0)
  FinalEnergyForecast <- add_columns(FinalEnergyForecast, addnm = setdiff(getItems(IFuelCons2,1),getItems(FinalEnergyForecast,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(FinalEnergyForecast)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  FinalEnergyForecast <- add_dimension(FinalEnergyForecast, dim = 3.4, add = "source", nm = "FinalEnergyForecast")
  
  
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
  x <- mbind(FinalEnergyItom, FinalEnergyForecast, CO2EmissionsITOM)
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
