#' readRatioTRANSIENCE_IndustrialModels Ratio!!!!!!!!!!!!!!!
#'
#' Read TRANSIENCE_IndustrialModels Ratio!!!!!!!!!!!!!!!
#'
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("RatioTRANSIENCE_IndustrialModels")
#' }
#' 
#' @importFrom utils read.csv
#' @importFrom dplyr filter select distinct mutate rename
#' @importFrom tidyr pivot_longer
#' @importFrom quitte as.quitte interpolate_missing_periods
#' @importFrom readxl read_excel
#' @importFrom gdx readGDX
#'
readRatioTRANSIENCE_IndustrialModels <- function() {
  
  x <- readSource("TRANSIENCE_IndustrialModels")

  ITOM_SBS <- toolGetMapping(name = "OPEN_PROM_ITOM_SBS.csv", type = "sectoral", where = "mrprom")
  ITOM_EF <- toolGetMapping(name = "OPEN_PROM_ITOM_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_EF <- toolGetMapping(name = "OPEN_PROM_FORECAST_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_SBS <- toolGetMapping(name = "OPEN_PROM_FORECAST_SBS.csv", type = "sectoral", where = "mrprom")
  FORECAST_regions <- toolGetMapping(name = "FORECAST_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  ITOM_regions <- toolGetMapping(name = "ITOM_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")

  FORECAST_EF <- FORECAST_EF %>%
    dplyr::filter(!is.na(FORECAST.Energy.Form) & trimws(FORECAST.Energy.Form) != "")
  FORECAST_EF <- FORECAST_EF %>%
    filter(`FORECAST.Energy.Form` %in% c("Electricity", "Hard coal", "Natural Gas", "Hydrogen" ))

  ITOM_EF <- ITOM_EF %>%
    dplyr::filter(!is.na(ITOM.Energy.Form) & trimws(ITOM.Energy.Form) != "")

  #regions
  FORECAST_regions <- FORECAST_regions %>%
    filter(!is.na(OPEN.PROM.regions) & OPEN.PROM.regions != "")

  FORECAST_regions <- FORECAST_regions %>%
    filter(!(`FORECAST.regions` %in% c("NO", "CH")))
  
  years <- as.character(readGDX("blabla 4.gdx", "datay"))
  years <- c(years, as.character(readGDX("blabla 4.gdx", "an")))
  years <- paste0("y", years)
  
  V03IronSteelSector <- readGDX("blabla 4.gdx", "V03IronSteelSector",field = "l")[getItems(x,1), years, ]
  
  hcl <- dimSums(V03IronSteelSector[,,c("HCL","LGN","BFG","COKE", "COG")],3)
  V03IronSteelSector[,,"HCL"] <- hcl
  
  FinalEnergyItom2025 <- x[,c("y2025"),"FinalEnergyItom"][,,"IS"]
  FinalEnergyItom2025 <- collapseDim(FinalEnergyItom2025, 3.4)
  FinalEnergyItom2025 <- collapseDim(FinalEnergyItom2025, 3.2)
  FinalEnergyItom2025 <- collapseDim(FinalEnergyItom2025, 3.1)
  
  FinalEnergyForecast2025 <- x[,c("y2025"),"FinalEnergyForecast"][,,"IS"]
  FinalEnergyForecast2025 <- collapseDim(FinalEnergyForecast2025, 3.4)
  FinalEnergyForecast2025 <- collapseDim(FinalEnergyForecast2025, 3.2)
  FinalEnergyForecast2025 <- collapseDim(FinalEnergyForecast2025, 3.1)
  
  RatioItom2025 <- FinalEnergyItom2025[ITOM_regions[["Country_OPEN_PROM"]],2025,ITOM_EF[["OPEN.PROM"]]] /
    V03IronSteelSector[ITOM_regions[["Country_OPEN_PROM"]],2025,ITOM_EF[["OPEN.PROM"]]]
  
  RatioItom2025[is.na(RatioItom2025)] <- 0
  RatioItom2025[is.infinite(RatioItom2025)] <- 1
  
  RatioForecast2025 <- FinalEnergyForecast2025[FORECAST_regions[["OPEN.PROM.regions"]],2025,FORECAST_EF[["OPEN.PROM"]]] /
    V03IronSteelSector[FORECAST_regions[["OPEN.PROM.regions"]],2025,FORECAST_EF[["OPEN.PROM"]]]
  
  RatioForecast2025[is.na(RatioForecast2025)] <- 0
  RatioForecast2025[is.infinite(RatioForecast2025)] <- 1
  
  RatioItom2025 <- add_columns(RatioItom2025, addnm = c("LGN","BFG","COKE", "COG"), dim = 3, fill = 1)
  RatioItom2025 <- add_columns(RatioItom2025, addnm = setdiff(getItems(x,1),getItems(RatioItom2025,1)), dim = 1, fill = 0)
  x <- x[,,"Iron and Steel",invert = T]
  RatioItom2025 <- add_columns(RatioItom2025, addnm = setdiff(getItems(x,3.3),getItems(RatioItom2025,3)), dim = 3, fill = 0)
  RatioItom2025 <- add_dimension(RatioItom2025, dim = 3.1, add = "variable", nm = "IS")
  RatioItom2025 <- add_dimension(RatioItom2025, dim = 3.1, add = "unit", nm = "ratio")
  RatioItom2025 <- add_columns(RatioItom2025, addnm = setdiff(getItems(x,3.1),getItems(RatioItom2025,3.2)), dim = 3.2, fill = 0)
  RatioItom2025 <- as.quitte(RatioItom2025) %>% as.magpie()
  
  RatioForecast2025 <- add_columns(RatioForecast2025, addnm = c("LGN","BFG","COKE", "COG"), dim = 3, fill = 1)
  RatioForecast2025 <- add_columns(RatioForecast2025, addnm = setdiff(getItems(x,1),getItems(RatioForecast2025,1)), dim = 1, fill = 0)
  RatioForecast2025 <- add_columns(RatioForecast2025, addnm = setdiff(getItems(x,3.3),getItems(RatioForecast2025,3)), dim = 3, fill = 0)
  RatioForecast2025 <- add_dimension(RatioForecast2025, dim = 3.1, add = "variable", nm = "IS")
  RatioForecast2025 <- add_dimension(RatioForecast2025, dim = 3.1, add = "unit", nm = "ratio")
  RatioForecast2025 <- add_columns(RatioForecast2025, addnm = setdiff(getItems(x,3.1),getItems(RatioForecast2025,3.2)), dim = 3.2, fill = 0)
  RatioForecast2025 <- as.quitte(RatioForecast2025) %>% as.magpie()
  
  RatioItom2025 <- add_dimension(RatioItom2025, dim = 3.4, add = "source", nm = "RatioItom2025")
  RatioForecast2025 <- add_dimension(RatioForecast2025, dim = 3.4, add = "source", nm = "RatioForecast2025")
  
  x <- mbind(RatioItom2025, RatioForecast2025)
  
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
