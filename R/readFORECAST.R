#' readFORECAST
#'
#' Read FORECAST
#'
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("FORECAST")
#' }
#'
#' @importFrom utils read.csv
#' @importFrom dplyr filter select distinct mutate rename
#' @importFrom tidyr pivot_longer
#' @importFrom quitte as.quitte interpolate_missing_periods
#' @importFrom readxl read_excel
#'
readFORECAST <- function(subtype = "INDUSTRY") {
  
  Forecast <- readxl::read_excel("FORECAST_industry_iamc.xlsx", sheet = "Sheet1")
  FORECAST_EF <- toolGetMapping(name = "OPEN_PROM_FORECAST_EF.csv", type = "sectoral", where = "mrprom")
  FORECAST_SBS <- toolGetMapping(name = "OPEN_PROM_FORECAST_SBS.csv", type = "sectoral", where = "mrprom")
  FORECAST_regions <- toolGetMapping(name = "FORECAST_OPEN_PROM_regions.csv", type = "regional", where = "mrprom")
  
  #----------------------------Forecast---------------------------------------
  Forecast <- Forecast %>%
    tidyr::pivot_longer(
      cols = `2025`:`2050`,
      names_to = "period",
      values_to = "value"
    ) %>%
    mutate(period = as.integer(period)) %>%
    dplyr::rename(ef = variable)
  
  Forecast <- as.quitte(Forecast) %>% as.magpie()
  
  Forecast <- collapseDim(Forecast, 3.2)
  Forecast <- collapseDim(Forecast, 3.1)
  
  # Get the third dimension
  ef <- getItems(Forecast, dim = 3)
  
  # Separate unit from variable
  unit <- sub("\\..*$", "", ef)
  variable <- sub("^[^.]*\\.", "", ef)
  
  # Split variables by |
  parts <- strsplit(variable, "|", fixed = TRUE)
  
  # Determine number of levels (minimum 6: 3.2 to 3.7)
  n_levels <- max(6, max(lengths(parts)))
  
  # Fill missing levels with NA
  parts_matrix <- t(vapply(
    parts,
    function(x) {
      c(x, rep(NA_character_, n_levels - length(x)))
    },
    character(n_levels)
  ))
  
  # Combine unit and variable levels
  new_dimnames <- cbind(unit, parts_matrix)
  
  # Combine levels into a single string
  new_names <- apply(new_dimnames, 1, paste, collapse = ".")
  
  # Assign new names
  dimnames(Forecast)[[3]] <- new_names
  
  # Number of levels in the third dimension
  n_levels <- length(strsplit(dimnames(Forecast)[[3]][1], ".", fixed = TRUE)[[1]])
  
  # Create dimension names
  new_names <- c("unit", paste0("ef", seq_len(n_levels - 1)))
  
  # Rename third dimension
  names(dimnames(Forecast))[3] <- paste(new_names, collapse = ".")
  
  FinalEnergyForecast <- Forecast[,,"Final Energy"]
  FinalEnergyForecast <- collapseDim(FinalEnergyForecast, 3.8)
  
  # Get all variable names
  vars <- dimnames(FinalEnergyForecast)[[3]]
  
  # Split into levels
  parts <- strsplit(vars, ".", fixed = TRUE)
  
  # Keep only variables where both 3.6 and 3.7 are NA
  keep <- vapply(parts, function(x) {
    x[6] == "NA" & x[7] == "NA"
  }, logical(1))
  
  # Filter FinalEnergyForecast
  FinalEnergyForecast <- FinalEnergyForecast[, , keep]
  
  dimnames(FinalEnergyForecast)[[3]] <- sub(
    "(\\.NA)+$", "",
    dimnames(FinalEnergyForecast)[[3]]
  )
  
  FinalEnergyForecast <- collapseDim(FinalEnergyForecast, 3.6)
  FinalEnergyForecast <- collapseDim(FinalEnergyForecast, 3.2)
  
  # Keep variables with at least one non-zero value
  keep <- apply(FinalEnergyForecast != 0 & !is.na(FinalEnergyForecast),
                3, any)
  
  # Filter MAGPIE object
  FinalEnergyForecast <- FinalEnergyForecast[, , keep]
  
  
  sectorForecast <- data.frame(
    Code = c("IS", "BM", "PP", "CH"),
    Sector = getItems(FinalEnergyForecast, 3.3)
  )
  
  FinalEnergyForecast <- toolAggregate(
    FinalEnergyForecast,
    dim = 3.3, rel = sectorForecast, from = "Sector", to = "Code"
  )
  
  EF_mapping <- data.frame(
    EF = c(
      "ELC", "HCL", "NGS", "BMSWAS", "H2F",
      "LGN", "RFO", "OGS", "CRO", "LPG"
    ),
    Energy_Form = c(
      "Electricity",
      "Hard Coal, Coke and Other Solids",
      "Natural Gas",
      "Biomass and Waste",
      "Hydrogen",
      "Lignite",
      "Residual Fuel Oil",
      "Other Gases",
      "Crude Oil and Feedstocks",
      "Liquefied Petroleum Gas"
    )
  )
  
  FinalEnergyForecast <- toolAggregate(
    FinalEnergyForecast,
    dim = 3.4, rel = EF_mapping, from = "Energy_Form", to = "EF"
  )
  
  EJ_to_Mtoe <- 1000 / 41.868
  
  FinalEnergyForecast <- FinalEnergyForecast * EJ_to_Mtoe
  
  getItems(FinalEnergyForecast, 3.1) <- "Mtoe"
  
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>%
    filter(!(region %in% c("NO", "CH")))
  
  FinalEnergyForecast[["region"]] <- toolCountry2isocode(FinalEnergyForecast[["region"]],, mapping = c("Japan" = "JPN"))
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>% as.magpie()
  
  if (subtype == "INDUSTRY") {
    FinalEnergyForecast <- FinalEnergyForecast[,,"Industry"]
  }
  
  if (subtype == "Non-Energy Use") {
    FinalEnergyForecast <- FinalEnergyForecast[,,"Non-Energy Use"]
  }
  
  FinalEnergyForecast <- collapseDim(FinalEnergyForecast, 3.2)
  
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>%
    select(-variable) %>%
    rename(
      variable = ef3,
      ef = ef4
    ) %>% as.quitte() %>% as.magpie()
  
  IFuelCons2 <- calcOutput(type = "IFuelCons2", aggregate = TRUE, regionmapping = "regionmappingOPDEV5.csv")
  IFuelCons2 <- add_dimension(IFuelCons2, dim = 3.3, add = "unit", nm = "Mtoe")
  names(dimnames(IFuelCons2))[3] <- "variable.ef.unit"
  IFuelCons2 <- as.quitte(IFuelCons2) %>% as.magpie()
  
  EFS <- toolGetMapping(paste0("EFS.csv"),
                            type = "blabla_export",
                            where = "mrprom")
  
  DSBS <- toolGetMapping(paste0("DSBS.csv"),
                        type = "blabla_export",
                        where = "mrprom")
  
  FinalEnergyForecast <- add_columns(FinalEnergyForecast, addnm = setdiff(getItems(IFuelCons2,3),getItems(FinalEnergyForecast,3)), dim = 3, fill = 0)
  FinalEnergyForecast <- add_columns(FinalEnergyForecast, addnm = setdiff(getItems(IFuelCons2,1),getItems(FinalEnergyForecast,1)), dim = 1, fill = 0)
 
  years_interpolation <- getYears(FinalEnergyForecast)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  FinalEnergyForecast <- as.quitte(FinalEnergyForecast) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  FinalEnergyForecast <- add_dimension(FinalEnergyForecast, dim = 3.4, add = "source", nm = paste0("FinalEnergy ", subtype))
  
  ##############################################Emissions
  CO2EmissionsForecast <- Forecast[,,"Emissions"]
  CO2EmissionsForecast <- collapseDim(CO2EmissionsForecast, 3.3)
  CO2EmissionsForecast <- collapseDim(CO2EmissionsForecast, 3.2)
  
  EnergyIndustry <- CO2EmissionsForecast[,,"Energy"]
  EnergyIndustry <- collapseDim(EnergyIndustry, 3.3)
  EnergyIndustry <- collapseDim(EnergyIndustry, 3.2)
  
  # Get all variable names
  vars <- dimnames(EnergyIndustry)[[3]]
  
  # Split into levels
  parts <- strsplit(vars, ".", fixed = TRUE)
  
  # Keep only variables where 3.8 is NA
  keep <- vapply(parts, function(x) {
    x[4] == "NA"
  }, logical(1))
  
  # Filter FinalEnergyForecast
  EnergyIndustry <- EnergyIndustry[, , keep]
  
  EnergyIndustry <- collapseDim(EnergyIndustry, 3.4)
  
  EnergyIndustry <- toolAggregate(
    EnergyIndustry,
    dim = 3.3, rel = sectorForecast, from = "Sector", to = "Code"
  )
  
  EnergyIndustry <- as.quitte(EnergyIndustry) %>%
    filter(!(region %in% c("NO", "CH")))
  
  EnergyIndustry[["region"]] <- toolCountry2isocode(EnergyIndustry[["region"]],, mapping = c("Japan" = "JPN"))
  
  EnergyIndustry <- as.quitte(EnergyIndustry) %>% as.magpie()
  
  EnergyIndustry <- collapseDim(EnergyIndustry, 3.2)
  
  EnergyIndustry <- as.quitte(EnergyIndustry) %>%
    select(-variable) %>%
    rename(
      variable = ef6
    ) %>% as.quitte() %>% as.magpie()
  
  EnergyIndustry <- add_columns(EnergyIndustry, addnm = setdiff(DSBS[["DSBS"]],getItems(EnergyIndustry,3.1)), dim = 3.1, fill = 0)
  EnergyIndustry <- add_columns(EnergyIndustry, addnm = setdiff(getItems(IFuelCons2,1),getItems(EnergyIndustry,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(EnergyIndustry)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  EnergyIndustry <- as.quitte(EnergyIndustry) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  EnergyIndustry <- add_dimension(EnergyIndustry, dim = 3.3, add = "ef", nm = paste0("Emissions"))
  EnergyIndustry <- add_dimension(EnergyIndustry, dim = 3.4, add = "source", nm = paste0("EnergyDemand"))
  
  ############################################## Final ########################
  x <- mbind(FinalEnergyForecast, EnergyIndustry)
  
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
