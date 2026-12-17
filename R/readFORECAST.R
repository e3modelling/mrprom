#' readFORECAST
#'
#' Read FORECAST, availabe subtype "INDUSTRY" or "Non-Energy Use"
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
  
  Forecast <- readxl::read_excel("FORECAST_industry_iamc_v2.xlsx", sheet = "Sheet1")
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
      "LGN", "RFO", "OGS", "CRO", "LPG",
      "Other"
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
      "Liquefied Petroleum Gas",
      "Other"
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
  
  EnergyIndustry <- add_dimension(EnergyIndustry, dim = 3.3, add = "ef", nm = paste0("Emissions_EnergyDemand"))
  EnergyIndustry <- add_dimension(EnergyIndustry, dim = 3.4, add = "source", nm = paste0("Emissions_EnergyDemand"))
  
  ######################Industrial_Processes Emissions
  Industrial_Processes <- CO2EmissionsForecast[,,"Industrial Processes"]
  # Get all variable names
  vars <- dimnames(Industrial_Processes)[[3]]
  
  # Split into levels
  parts <- strsplit(vars, ".", fixed = TRUE)
  
  # Keep only variables where 3.8 is NA
  keep <- vapply(parts, function(x) {
    x[4] == "NA" & x[5] == "NA" & x[6] == "NA"
  }, logical(1))
  
  # Filter FinalEnergyForecast
  Industrial_Processes <- Industrial_Processes[, , keep]
  
  Industrial_Processes <- collapseDim(Industrial_Processes, 3.6)
  Industrial_Processes <- collapseDim(Industrial_Processes, 3.5)
  Industrial_Processes <- collapseDim(Industrial_Processes, 3.4)
  
  Industrial_Processes <- toolAggregate(
    Industrial_Processes,
    dim = 3.3, rel = sectorForecast, from = "Sector", to = "Code"
  )
  
  Industrial_Processes <- as.quitte(Industrial_Processes) %>%
    filter(!(region %in% c("NO", "CH")))
  
  Industrial_Processes[["region"]] <- toolCountry2isocode(Industrial_Processes[["region"]],, mapping = c("Japan" = "JPN"))
  
  Industrial_Processes <- as.quitte(Industrial_Processes) %>% as.magpie()
  
  Industrial_Processes <- collapseDim(Industrial_Processes, 3.2)
  
  Industrial_Processes <- as.quitte(Industrial_Processes) %>%
    select(-variable) %>%
    rename(
      variable = ef4
    ) %>% as.quitte() %>% as.magpie()
  
  Industrial_Processes <- add_columns(Industrial_Processes, addnm = setdiff(DSBS[["DSBS"]],getItems(Industrial_Processes,3.1)), dim = 3.1, fill = 0)
  Industrial_Processes <- add_columns(Industrial_Processes, addnm = setdiff(getItems(IFuelCons2,1),getItems(Industrial_Processes,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(Industrial_Processes)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  Industrial_Processes <- as.quitte(Industrial_Processes) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  Industrial_Processes <- add_dimension(Industrial_Processes, dim = 3.3, add = "ef", nm = paste0("Emissions_Industrial_Processes"))
  Industrial_Processes <- add_dimension(Industrial_Processes, dim = 3.4, add = "source", nm = paste0("Emissions_Industrial_Processes"))
  
  ######################Carbon Balance
  Carbon_Balance <- CO2EmissionsForecast[,,"Carbon Balance"]
  # Get all variable names
  vars <- dimnames(Carbon_Balance)[[3]]
  
  # Split into levels
  parts <- strsplit(vars, ".", fixed = TRUE)
  
  # Keep only variables where 3.8 is NA
  keep <- vapply(parts, function(x) {
    x[5] == "NA" & x[6] == "NA"
  }, logical(1))
  
  # Filter FinalEnergyForecast
  Carbon_Balance <- Carbon_Balance[, , keep]
  
  Carbon_Balance <- collapseDim(Carbon_Balance, 3.6)
  Carbon_Balance <- collapseDim(Carbon_Balance, 3.5)
  Carbon_Balance <- collapseDim(Carbon_Balance, 3.4)
  
  Carbon_Balance <- toolAggregate(
    Carbon_Balance,
    dim = 3.3, rel = sectorForecast, from = "Sector", to = "Code"
  )
  
  Carbon_Balance <- as.quitte(Carbon_Balance) %>%
    filter(!(region %in% c("NO", "CH")))
  
  Carbon_Balance[["region"]] <- toolCountry2isocode(Carbon_Balance[["region"]],, mapping = c("Japan" = "JPN"))
  
  Carbon_Balance <- as.quitte(Carbon_Balance) %>% as.magpie()
  
  Carbon_Balance <- collapseDim(Carbon_Balance, 3.2)
  
  Carbon_Balance <- as.quitte(Carbon_Balance) %>%
    select(-variable) %>%
    rename(
      variable = ef4
    ) %>% as.quitte() %>% as.magpie()
  
  Carbon_Balance <- add_columns(Carbon_Balance, addnm = setdiff(DSBS[["DSBS"]],getItems(Carbon_Balance,3.1)), dim = 3.1, fill = 0)
  Carbon_Balance <- add_columns(Carbon_Balance, addnm = setdiff(getItems(IFuelCons2,1),getItems(Carbon_Balance,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(Carbon_Balance)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  Carbon_Balance <- as.quitte(Carbon_Balance) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  Carbon_Balance <- add_dimension(Carbon_Balance, dim = 3.3, add = "ef", nm = paste0("Emissions_Carbon_Balance"))
  Carbon_Balance <- add_dimension(Carbon_Balance, dim = 3.4, add = "source", nm = paste0("Emissions_Carbon_Balance"))
  
  ##############################################Carbon Capture Industrial Processes
  Carbon_Capture_Industrial_Processes <- Forecast[,,"Carbon Capture"]
  Carbon_Capture_Industrial_Processes <- collapseDim(Carbon_Capture_Industrial_Processes, 3.2)
  
  Carbon_Capture_Industrial_Processes <- Carbon_Capture_Industrial_Processes[,,"Industrial Processes"]
  Carbon_Capture_Industrial_Processes <- collapseDim(Carbon_Capture_Industrial_Processes, 3.7)
  Carbon_Capture_Industrial_Processes <- collapseDim(Carbon_Capture_Industrial_Processes, 3.6)
  Carbon_Capture_Industrial_Processes <- collapseDim(Carbon_Capture_Industrial_Processes, 3.5)
  
  # Get all variable names
  vars <- dimnames(Carbon_Capture_Industrial_Processes)[[3]]
  
  # Split into levels
  parts <- strsplit(vars, ".", fixed = TRUE)
  
  # Keep only variables where 3.8 is NA
  keep <- vapply(parts, function(x) {
    x[4] == "NA"
  }, logical(1))
  
  # Filter FinalEnergyForecast
  Carbon_Capture_Industrial_Processes <- Carbon_Capture_Industrial_Processes[, , keep]
  
  Carbon_Capture_Industrial_Processes <- collapseDim(Carbon_Capture_Industrial_Processes, 3.4)
  
  Carbon_Capture_Industrial_Processes <- toolAggregate(
    Carbon_Capture_Industrial_Processes,
    dim = 3.3, rel = sectorForecast, from = "Sector", to = "Code"
  )
  
  Carbon_Capture_Industrial_Processes <- as.quitte(Carbon_Capture_Industrial_Processes) %>%
    filter(!(region %in% c("NO", "CH")))
  
  Carbon_Capture_Industrial_Processes[["region"]] <- toolCountry2isocode(Carbon_Capture_Industrial_Processes[["region"]],, mapping = c("Japan" = "JPN"))
  
  Carbon_Capture_Industrial_Processes <- as.quitte(Carbon_Capture_Industrial_Processes) %>% as.magpie()
  
  Carbon_Capture_Industrial_Processes <- collapseDim(Carbon_Capture_Industrial_Processes, 3.2)
  
  Carbon_Capture_Industrial_Processes <- as.quitte(Carbon_Capture_Industrial_Processes) %>%
    select(-variable) %>%
    rename(
      variable = ef3
    ) %>% as.quitte() %>% as.magpie()
  
  Carbon_Capture_Industrial_Processes <- add_columns(Carbon_Capture_Industrial_Processes, addnm = setdiff(DSBS[["DSBS"]],getItems(Carbon_Capture_Industrial_Processes,3.1)), dim = 3.1, fill = 0)
  Carbon_Capture_Industrial_Processes <- add_columns(Carbon_Capture_Industrial_Processes, addnm = setdiff(getItems(IFuelCons2,1),getItems(Carbon_Capture_Industrial_Processes,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(Carbon_Capture_Industrial_Processes)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  Carbon_Capture_Industrial_Processes <- as.quitte(Carbon_Capture_Industrial_Processes) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  Carbon_Capture_Industrial_Processes <- add_dimension(Carbon_Capture_Industrial_Processes, dim = 3.3, add = "ef", nm = paste0("Carbon_Capture_Industrial_Processes"))
  Carbon_Capture_Industrial_Processes <- add_dimension(Carbon_Capture_Industrial_Processes, dim = 3.4, add = "source", nm = paste0("Carbon_Capture_Industrial_Processes"))
  
  ##############################################Carbon Capture Demand
  Carbon_Capture <- Forecast[,,"Carbon Capture"]
  Carbon_Capture <- collapseDim(Carbon_Capture, 3.3)
  Carbon_Capture <- collapseDim(Carbon_Capture, 3.2)
  
  Carbon_Capture <- Carbon_Capture[,,"Demand"]
  Carbon_Capture <- collapseDim(Carbon_Capture, 3.3)
  Carbon_Capture <- collapseDim(Carbon_Capture, 3.2)
  
  # Get all variable names
  vars <- dimnames(Carbon_Capture)[[3]]
  
  # Split into levels
  parts <- strsplit(vars, ".", fixed = TRUE)
  
  # Keep only variables where 3.8 is NA
  keep <- vapply(parts, function(x) {
    x[3] == "NA" & x[4] == "NA"
  }, logical(1))
  
  # Filter FinalEnergyForecast
  Carbon_Capture <- Carbon_Capture[, , keep]
  
  Carbon_Capture <- collapseDim(Carbon_Capture, 3.4)
  
  Carbon_Capture <- toolAggregate(
    Carbon_Capture,
    dim = 3.2, rel = sectorForecast, from = "Sector", to = "Code"
  )
  
  Carbon_Capture <- as.quitte(Carbon_Capture) %>%
    filter(!(region %in% c("NO", "CH")))
  
  Carbon_Capture[["region"]] <- toolCountry2isocode(Carbon_Capture[["region"]],, mapping = c("Japan" = "JPN"))
  
  Carbon_Capture <- as.quitte(Carbon_Capture) %>% as.magpie()
  
  Carbon_Capture <- collapseDim(Carbon_Capture, 3.3)
  
  Carbon_Capture <- as.quitte(Carbon_Capture) %>%
    select(-variable) %>%
    rename(
      variable = ef5
    ) %>% as.quitte() %>% as.magpie()
  
  Carbon_Capture <- add_columns(Carbon_Capture, addnm = setdiff(DSBS[["DSBS"]],getItems(Carbon_Capture,3.1)), dim = 3.1, fill = 0)
  Carbon_Capture <- add_columns(Carbon_Capture, addnm = setdiff(getItems(IFuelCons2,1),getItems(Carbon_Capture,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(Carbon_Capture)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  Carbon_Capture <- as.quitte(Carbon_Capture) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  Carbon_Capture <- add_dimension(Carbon_Capture, dim = 3.3, add = "ef", nm = paste0("Carbon_Capture_Demand"))
  Carbon_Capture <- add_dimension(Carbon_Capture, dim = 3.4, add = "source", nm = paste0("Carbon_Capture_Demand"))
  
  ##############################################Production
  Production <- Forecast[,,"Production"]
  Production_Iron_Steel <- Production[,,"Iron and Steel"]
  Production_Iron_Steel <- dimSums(Production_Iron_Steel, 3, na.rm = TRUE)
  getItems(Production_Iron_Steel, 3) <- "IS"
  
  Production_Petrochemicals <- Production[,,c("Mt/yr.Production.Chemicals & Petrochemicals.High-Value Chemicals.NA.NA.NA.NA",
                                              "Mt/yr.Production.Chemicals & Petrochemicals.Ammonia.NA.NA.NA.NA")]
  
  Production_Petrochemicals <- dimSums(Production_Petrochemicals, 3, na.rm = TRUE)
  getItems(Production_Petrochemicals, 3) <- "CH"
  
  Production_Non_Metallic_Minerals <- Production[,,"Non Metallic Minerals"]
  Production_Non_Metallic_Minerals <- dimSums(Production_Non_Metallic_Minerals, 3, na.rm = TRUE)
  getItems(Production_Non_Metallic_Minerals, 3) <- "BM"
  
  Production_Paper_Pulp <- Production[,,"Paper and Pulp"]
  Production_Paper_Pulp <- dimSums(Production_Paper_Pulp, 3, na.rm = TRUE)
  getItems(Production_Paper_Pulp, 3) <- "PP"
  
  Production_Forecast <- mbind(Production_Iron_Steel, Production_Petrochemicals, Production_Non_Metallic_Minerals, Production_Paper_Pulp)
  
  Production_Forecast <- as.quitte(Production_Forecast) %>% as.magpie()
  
  Production_Forecast <- as.quitte(Production_Forecast) %>%
    filter(!(region %in% c("NO", "CH")))
  
  Production_Forecast[["region"]] <- toolCountry2isocode(Production_Forecast[["region"]],, mapping = c("Japan" = "JPN"))
  
  Production_Forecast <- as.quitte(Production_Forecast) %>% as.magpie()
  
  Production_Forecast <- add_columns(Production_Forecast, addnm = setdiff(DSBS[["DSBS"]],getItems(Production_Forecast,3.1)), dim = 3.1, fill = 0)
  Production_Forecast <- add_columns(Production_Forecast, addnm = setdiff(getItems(IFuelCons2,1),getItems(Production_Forecast,1)), dim = 1, fill = 0)
  
  years_interpolation <- getYears(Production_Forecast)
  years_interpolation <- sub("^y", "", years_interpolation)
  
  Production_Forecast <- add_dimension(Production_Forecast, dim = 3.3, add = "unit", nm = paste0("Mt/yr"))
  
  Production_Forecast <- as.quitte(Production_Forecast) %>%
    interpolate_missing_periods(period = max(years_interpolation) : min(years_interpolation),
                                expand.values = TRUE) %>% as.magpie()
  
  Production_Forecast <- add_dimension(Production_Forecast, dim = 3.3, add = "ef", nm = paste0("Production_Forecast"))
  Production_Forecast <- add_dimension(Production_Forecast, dim = 3.4, add = "source", nm = paste0("Production_Forecast"))
  
  ############################################## Final ########################
  x <- mbind(FinalEnergyForecast, EnergyIndustry, Industrial_Processes,
             Carbon_Balance, Carbon_Capture, Carbon_Capture_Industrial_Processes,
             Production_Forecast)
  
  x[is.na(x)] <- 0
  
  list(x = x,
       weight = NULL,
       description = c(category = "Forecast, Final Energy, Emissions, Carbom Forecast",
                       type = "Forecast",
                       filename = "SteelFinalEnergy.xlsx",
                       `Indicative size (MB)` = 0.58,
                       dimensions = "4D",
                       unit = "Mtoe",
                       Confidential = "project"))
}
