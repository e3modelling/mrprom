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
readRatioTRANSIENCE_IndustrialModels <- function(subtype = "INDUSTRY") {
  
  x <- readSource("TRANSIENCE_IndustrialModels")
  
  x <- x[,,"Iron and Steel", invert = TRUE]
  
  FORECAST <- readSource("FORECAST", subtype)

  FORECAST_regions <- toolGetMapping(name = "FORECAST_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  FORECAST_regions <- FORECAST_regions %>%
    filter(!(`FORECAST.regions` %in% c("NO", "CH")))
  
  ITOM_SBS <- toolGetMapping(name = "OPEN_PROM_ITOM_SBS.csv", type = "sectoral", where = "mrprom")
  ITOM_EF <- toolGetMapping(name = "OPEN_PROM_ITOM_EF.csv", type = "sectoral", where = "mrprom")
  ITOM_regions <- toolGetMapping(name = "ITOM_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")

  ITOM_EF <- ITOM_EF %>%
    dplyr::filter(!is.na(ITOM.Energy.Form) & trimws(ITOM.Energy.Form) != "")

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
  
  RatioItom2025 <- FinalEnergyItom2025[ITOM_regions[["Country_OPEN_PROM"]],2025,ITOM_EF[["OPEN.PROM"]]] /
    V03IronSteelSector[ITOM_regions[["Country_OPEN_PROM"]],2025,ITOM_EF[["OPEN.PROM"]]]
  
  RatioItom2025[is.na(RatioItom2025)] <- 0
  RatioItom2025[is.infinite(RatioItom2025)] <- 1
  
  ############################forecast IS
  if (subtype == "INDUSTRY") {
    FinalEnergyForecast2025_IS <- collapseDim(FORECAST[,,"FinalEnergy INDUSTRY"][,,"IS"], 3.4)
  }
  
  if (subtype == "Non-Energy Use") {
    FinalEnergyForecast2025_IS <- collapseDim(FORECAST[,,"FinalEnergy Non-Energy Use"][,,"IS"], 3.4)
  }
  
  FinalEnergyForecast2025_IS <- collapseDim(FinalEnergyForecast2025_IS, 3.2)
  FinalEnergyForecast2025_IS <- collapseDim(FinalEnergyForecast2025_IS, 3.1)
  
  RatioForecast2025_IS <- FinalEnergyForecast2025_IS[,2025,] /
    V03IronSteelSector[,2025,getItems(FinalEnergyForecast2025_IS,3)]
  
  RatioForecast2025_IS[is.na(RatioForecast2025_IS)] <- 0
  RatioForecast2025_IS[is.infinite(RatioForecast2025_IS)] <- 1
  
  RatioForecast2025_IS <- add_dimension(RatioForecast2025_IS, dim = 3.1, add = "variable", nm = "IS")
  
  ########################forecast REST
  if (subtype == "INDUSTRY") {
    FinalEnergyForecast2025 <- collapseDim(FORECAST[,,"FinalEnergy INDUSTRY"], 3.4)
  }
  
  if (subtype == "Non-Energy Use") {
    FinalEnergyForecast2025 <- collapseDim(FORECAST[,,"FinalEnergy Non-Energy Use"], 3.4)
  }
  
  FinalEnergyForecast2025_rest <- FinalEnergyForecast2025[,,"IS", invert = TRUE]
  FinalEnergyForecast2025_rest <- collapseDim(FinalEnergyForecast2025_rest, 3.2)
  
  VmFinalEnergy <- readGDX("blabla 4.gdx", "VmFinalEnergy",field = "l")[getItems(x,1), years, ]
  
  hcl <- dimSums(VmFinalEnergy[,,c("HCL","LGN","BFG","COKE", "COG")],3)
  VmFinalEnergy[,,"HCL"] <- hcl
  
  if (subtype == "Non-Energy Use") {
    FinalEnergyForecast2025_rest <- FinalEnergyForecast2025_rest[,,"Other", invert = TRUE]
  }
  
  FinalEnergyForecast2025_rest <- FinalEnergyForecast2025_rest[,2025,] /
    VmFinalEnergy[,2025,getItems(FinalEnergyForecast2025_rest,3)]
  
  FinalEnergyForecast2025_rest[is.na(FinalEnergyForecast2025_rest)] <- 0
  FinalEnergyForecast2025_rest[is.infinite(FinalEnergyForecast2025_rest)] <- 1
  
  RatioItom2025 <- add_columns(RatioItom2025, addnm = c("LGN","BFG","COKE", "COG"), dim = 3, fill = 1)
  RatioItom2025 <- add_columns(RatioItom2025, addnm = setdiff(getItems(x,1),getItems(RatioItom2025,1)), dim = 1, fill = 0)
 
  RatioItom2025 <- add_columns(RatioItom2025, addnm = setdiff(getItems(x,3.3),getItems(RatioItom2025,3)), dim = 3, fill = 0)
  RatioItom2025 <- add_dimension(RatioItom2025, dim = 3.1, add = "variable", nm = "IS")
  RatioItom2025 <- add_dimension(RatioItom2025, dim = 3.1, add = "unit", nm = "ratio")
  RatioItom2025 <- add_columns(RatioItom2025, addnm = setdiff(getItems(x,3.1),getItems(RatioItom2025,3.2)), dim = 3.2, fill = 0)
  RatioItom2025 <- as.quitte(RatioItom2025) %>% as.magpie()
  
  FinalEnergyForecast2025 <- mbind(FinalEnergyForecast2025_rest, RatioForecast2025_IS)
  
  FinalEnergyForecast2025 <- FinalEnergyForecast2025[FORECAST_regions[,"OPEN.PROM.regions"],,]
  
  FinalEnergyForecast2025[,, c("LGN","BFG","COKE", "COG")] <- 1
  FinalEnergyForecast2025 <- add_columns(FinalEnergyForecast2025, addnm = setdiff(getItems(x,1),getItems(FinalEnergyForecast2025,1)), dim = 1, fill = 0)
  # FinalEnergyForecast2025 <- add_columns(FinalEnergyForecast2025, addnm = setdiff(getItems(x,3.3),getItems(FinalEnergyForecast2025,3.2)), dim = 3, fill = 0)
  # FinalEnergyForecast2025 <- add_dimension(FinalEnergyForecast2025, dim = 3.1, add = "variable", nm = "IS")
  FinalEnergyForecast2025 <- add_dimension(FinalEnergyForecast2025, dim = 3.2, add = "unit", nm = "ratio")
  # FinalEnergyForecast2025 <- add_columns(FinalEnergyForecast2025, addnm = setdiff(getItems(x,3.1),getItems(FinalEnergyForecast2025,3.1)), dim = 3.2, fill = 0)
  FinalEnergyForecast2025 <- as.quitte(FinalEnergyForecast2025) %>% as.magpie()
  
  RatioItom2025 <- add_dimension(RatioItom2025, dim = 3.4, add = "source", nm = "RatioItom2025")
  RatioForecast2025 <- add_dimension(FinalEnergyForecast2025, dim = 3.4, add = "source", nm = "RatioForecast2025")
  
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
