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
  
  # x <- readSource("TRANSIENCE_IndustrialModels")
  # 
  # ITOM_SBS <- toolGetMapping(name = "OPEN_PROM_ITOM_SBS.csv", type = "sectoral", where = "mrprom")
  # ITOM_EF <- toolGetMapping(name = "OPEN_PROM_ITOM_EF.csv", type = "sectoral", where = "mrprom")
  # FORECAST_EF <- toolGetMapping(name = "OPEN_PROM_FORECAST_EF.csv", type = "sectoral", where = "mrprom")
  # FORECAST_SBS <- toolGetMapping(name = "OPEN_PROM_FORECAST_SBS.csv", type = "sectoral", where = "mrprom")
  # FORECAST_regions <- toolGetMapping(name = "FORECAST_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  # ITOM_regions <- toolGetMapping(name = "ITOM_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  # 
  # FORECAST_EF <- FORECAST_EF %>%
  #   dplyr::filter(!is.na(FORECAST.Energy.Form) & trimws(FORECAST.Energy.Form) != "")
  # FORECAST_EF <- FORECAST_EF %>%
  #   filter(`OPEN.PROM` %in% getItems(x[,,"FinalEnergyForecast"], 3.3))
  # 
  # ITOM_EF <- ITOM_EF %>%
  #   dplyr::filter(!is.na(ITOM.Energy.Form) & trimws(ITOM.Energy.Form) != "")
  # 
  # #regions
  # FORECAST_regions <- FORECAST_regions %>%
  #   filter(!is.na(OPEN.PROM.regions) & OPEN.PROM.regions != "")
  # 
  # FORECAST_regions <- FORECAST_regions %>%
  #   filter(!(`FORECAST.regions` %in% c("NO", "CH")))
  FinalEnergyForecast <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyForecast")
  FinalEnergyItom <- readxl::read_excel("SteelFinalEnergy.xlsx", sheet = "FinalEnergyItom")
  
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
    filter(!(`FORECAST.regions` %in% c("NO", "CH")))
  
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
  
  x <- mbind(FinalEnergyItom, FinalEnergyForecast)
  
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
