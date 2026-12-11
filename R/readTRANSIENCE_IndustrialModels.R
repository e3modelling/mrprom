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
#' @importFrom dplyr filter select distinct
#' @importFrom tidyr pivot_longer
#' @importFrom quitte as.quitte
#' @importFrom readxl read_excel excel_sheets
#'
readTRANSIENCE_IndustrialModels <- function() {
  
  FinalEnergyForecast <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyForecast")
  FinalEnergyItom <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyItom")
  
  ITOM_SBS <- toolGetMapping(name = "OPEN_PROM_ITOM_SBS.csv", type = "sectoral", where = "mrprom")
  ITOM_EF <- toolGetMapping(name = "OPEN_PROM_ITOM_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_EF <- toolGetMapping(name = "OPEN_PROM_FORECAST_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_SBS <- toolGetMapping(name = "OPEN_PROM_FORECAST_SBS.csv", type = "sectoral", where = "mrprom")
  FORECAST_regions <- toolGetMapping(name = "FORECAST_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  ITOM_regions <- toolGetMapping(name = "ITOM_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  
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
  
  x <- as.quitte(x)
  x <- as.magpie(x)
  
  x[is.na(x)] <- 0
  
  list(x = x,
       weight = NULL,
       description = c(category = "Greenhouse Gas Emissions",
                       type = "Emissions|CO2|Industrial Processes",
                       filename = "Emissions|CO2|Industrial Processes.xlsx",
                       `Indicative size (MB)` = 0.101,
                       dimensions = "2D",
                       unit = "Mt CO2/yr",
                       Confidential = "project"))
}
