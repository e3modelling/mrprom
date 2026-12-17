#' fullOPEN-PROM
#'
#' Read in several files with data from GEME3, IRF and WDI_PA and convert it
#' to a csv file.
#' The dataset contains several data types about transport, traffic, air
#' transport passengers per country and per year and Production Level and
#' Unit Cost data.
#'
#' @return The read-in data into a magpie object.
#'
#' @author Anastasis Giannousakis, Fotis Sioutas
#'
#' @importFrom dplyr %>% select left_join mutate filter distinct
#' @importFrom tidyr pivot_wider expand nesting extract
#' @importFrom stringr str_replace
#' @importFrom quitte as.quitte
#' @importFrom utils write.table
#'
#' @examples
#' \dontrun{
#' a <- retrieveData("OPEN_PROM", regionmapping = "regionmappingOP.csv")
#' }
fullOPEN_PROM <- function() {
  # compute weights for aggregation by population
  map <- toolGetMapping(getConfig("regionmapping"), "regional", where = "mrprom")

  # population
  population <- calcOutput(type = "POP", aggregate = FALSE)
  population <- as.quitte(population)

  names(population) <- sub("region", "ISO3.Code", names(population))

  ## add mapping to population
  population <- left_join(population, map, by = "ISO3.Code")
  weights <- NULL
  value <- NULL
  period <- NULL
  # take the sum of population of each region
  POP <- mutate(population, weights = sum(value, na.rm = TRUE), .by = c("Region.Code", "period"))
  # compute weights by deviding the population of country with the sum of region
  POP["weights"] <- POP["value"] / POP["weights"]
  # select period 2020 for the weights
  POP <- POP %>% filter(period == 2020)
  POP <- POP %>% select(c("ISO3.Code", "weights"))
  names(POP) <- sub("ISO3.Code", "region", names(POP))
  names(POP) <- sub("weights", "value", names(POP))
  POP <- as.magpie(as.quitte(POP))
  POP <- collapseDim(POP, dim = 3.1)

  x <- calcOutput("IFullACTV", aggregate = TRUE)
  transport <- x[, , setdiff(getItems(x, 3.2), "(Missing)")]
  x <- x[, , "(Missing)"] # to-do, fill the units
  # period-to-period growth ratio for DOMSE, INDSE, NENSE
  growth <- as.quitte(x) %>%
    arrange(region, variable, period) %>% # Sort by region, variable, and period
    group_by(region, variable) %>% # Group by region and variable
    mutate(
      prev_value = lag(value),
      diff_ratio = value / if_else(prev_value == 0, 1, prev_value)
    ) %>%
    ungroup()

  growth <- select(growth, c("region", "variable", "unit", "period", "diff_ratio"))
  names(growth) <- sub("diff_ratio", "value", names(growth))
  # average (2018–2030) if the period is before 2018
  df <- growth %>%
    group_by(region, variable) %>%
    mutate(
      value_2018_2030 = mean(value[period >= 2018 & period <= 2030], na.rm = TRUE), # average of 2010–2017
      value = ifelse(period < 2018, value_2018_2030, value)
    ) %>%
    ungroup() %>%
    select(-value_2018_2030)
  x <- as.quitte(df) %>% as.magpie()
  # add units
  x <- add_dimension(x, dim = 3.2, nm = "%", add = "unit")
  x <- mbind(x, transport)
  xq <- as.quitte(x) %>%
    select(c("period", "region", "value", "variable")) %>%
    pivot_wider(names_from = "variable")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iActv.csvr")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iACTV.csvr",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IACTV_OP_GEM", aggregate = TRUE)
  transport <- x[, , setdiff(getItems(x, 3.2), "(Missing)")]
  x <- x[, , "(Missing)"] # to-do, fill the units
  # period-to-period growth ratio for DOMSE, INDSE, NENSE
  growth <- as.quitte(x) %>%
    arrange(region, variable, period) %>% # Sort by region, variable, and period
    group_by(region, variable) %>% # Group by region and variable
    mutate(
      prev_value = lag(value),
      diff_ratio = value / if_else(prev_value == 0, 1, prev_value)
    ) %>%
    ungroup()

  growth <- select(growth, c("region", "variable", "unit", "period", "diff_ratio"))
  names(growth) <- sub("diff_ratio", "value", names(growth))
  # average (2018–2030) if the period is before 2018
  df <- growth %>%
    group_by(region, variable) %>%
    mutate(
      value_2018_2030 = mean(value[period >= 2018 & period <= 2030], na.rm = TRUE), # average of 2010–2017
      value = ifelse(period < 2018, value_2018_2030, value)
    ) %>%
    ungroup() %>%
    select(-value_2018_2030)
  x <- as.quitte(df) %>% as.magpie()
  # add units
  x <- add_dimension(x, dim = 3.2, nm = "%", add = "unit")
  x <- mbind(x, transport)
  xq <- as.quitte(x) %>%
    select(c("period", "region", "value", "variable")) %>%
    pivot_wider(names_from = "variable")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iActvOPGEM.csvr")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iActvOPGEM.csvr",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("POP", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("period", "region", "value")) %>%
    pivot_wider(names_from = "region")
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPop.csvr")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPop.csvr",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput("StockPC", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("period", "region", "tech", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iStockPC.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iStockPC.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput("ISFC", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "period", "tech", "fuel", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iSFC.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iSFC.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("iGDP", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("period", "region", "value")) %>%
    pivot_wider(names_from = "region")
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iGDP.csvr")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iGDP.csvr",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IFuelCons2", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("period", "value", "region", "dsbs", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iFuelCons.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iFuelCons.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IFuelPrice", aggregate = FALSE)
  # POP is weights for aggregation, perform aggregation
  x <- toolAggregate(x, weight = POP, rel = map, from = "ISO3.Code", to = "Region.Code")
  # Replace existing BMSWAS keys with annual regional MAgPIE prices.
  # The source is kUSD2015/toe; toolReplaceBMSWASPrice converts it back to
  # IFuelPrice's USD2015/toe before this file is written.
  xq <- toolReplaceBMSWASPrice(x)
  # write input data file that GAMS can read
  xq <- xq[!is.na(xq[["value"]]), ] %>%
    select(c("period", "value", "region", "variable", "new")) %>% # nolint
    pivot_wider(names_from = "period") # nolint
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iFuelPrice.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iFuelPrice.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("INewReg", aggregate = TRUE)
  # write input data file that GAMS can read
  xq <- as.quitte(x) %>%
    select(c("period", "value", "region")) %>% # nolint
    pivot_wider(names_from = "period") # nolint
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iNewReg.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iNewReg.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  suppressWarnings({
    x <- calcOutput("ITransChar", aggregate = FALSE)
  })
  # POP is weights for aggregation, perform aggregation
  x <- toolAggregate(x, weight = POP, rel = map, from = "ISO3.Code", to = "Region.Code")
  # write input data file that GAMS can read
  xq <- as.quitte(x)
  xq <- xq[!is.na(xq[["value"]]), ] %>%
    select(c("period", "value", "region", "variable")) %>% # nolint
    pivot_wider(names_from = "period") # nolint
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iTransChar.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iTransChar.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IDataShareBlend", aggregate = TRUE) %>%
    as.quitte() %>%
    select(region, period, dsbs, ef, value) %>%
    pivot_wider(names_from = period, values_from = value)

  fheader <- paste("dummy,dummy,dummy", paste(colnames(x)[4:length(colnames(x))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataShareBlend.csv")
  write.table(x,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataShareBlend.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IDataDistrLosses", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataDistrLosses.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataDistrLosses.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IDataOwnConsEne", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "period", "sector", "efs", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("region,sector,efs", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataOwnConsEne.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataOwnConsEne.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IRatioBranchOwnCons", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "period", "sector", "variable", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iRatioBranchOwnCons.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iRatioBranchOwnCons.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput("IDataTrade", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "period", "flow", "variable", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataTrade.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataTrade.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IDataTransTech", aggregate = FALSE)
  x <- as.quitte(x)
  x <- select(x, c("transfinal", "ttech", "value", "variable", "period")) %>%
    pivot_wider(names_from = "period")
  xq <- x
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataTransTech.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataTransTech.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  suppressWarnings({
    x <- calcOutput("IEnvPolicies", aggregate = FALSE)
  })
  # POP is weights for aggregation, perform aggregation
  weight_EMI_CO2 <- readSource("PIK", convert = TRUE)
  weight_EMI_CO2 <- weight_EMI_CO2[, 2020, "Energy.MtCO2.CO2"]
  weight_EMI_CO2[is.na(weight_EMI_CO2)] <- 0
  x <- toolAggregate(x, weight = weight_EMI_CO2, rel = map, from = "ISO3.Code", to = "Region.Code")
  xq <- as.quitte(x) %>%
    select(c("region", "policies_set", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iEnvPolicies.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iEnvPolicies.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataElecProd", mode = "NonCHP", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataElecProdNonCHP.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataElecProdNonCHP.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "FIT", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("region,tech", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iFIT.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iFIT.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataElecProd", mode = "CHP", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataElecProdCHP.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataElecProdCHP.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataHeatProd", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "tech", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataHeatProd.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataHeatProd.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IVarCost", aggregate = FALSE)
  xq <- as.quitte(x) %>%
    select(c("variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iVarCost.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iVarCost.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput(type = "IDataPlantEffByType", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "variable", "period", "eff", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataPlantEffByType.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataPlantEffByType.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataTechLftPlaType", aggregate = FALSE)
  xq <- as.quitte(x) %>%
    select(c("variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy", "LFT", sep = ",")
  writeLines(fheader, con = "iDataTechLftPlaType.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataTechLftPlaType.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IAvailRate", aggregate = FALSE)
  w <- x
  w[, ] <- ifelse(x[, ] == 0, 0, 1)
  x <- toolAggregate(x,
    weight = w, zeroWeight = "allow",
    rel = map, from = "ISO3.Code", to = "Region.Code"
  )
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iAvailRate.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iAvailRate.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IChpPowGen", aggregate = FALSE)
  xq <- as.quitte(x) %>%
    select(c("technology", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy", "dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iChpPowGen.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iChpPowGen.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IFixOandMCost", aggregate = FALSE)
  # POP is weights for aggregation, perform aggregation
  x <- toolAggregate(x, weight = POP, rel = map, from = "ISO3.Code", to = "Region.Code")
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iFixOandMCost.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iFixOandMCost.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IGrossCapCosSubRen", aggregate = FALSE)
  # POP is weights for aggregation, perform aggregation
  x <- toolAggregate(x, weight = POP, rel = map, from = "ISO3.Code", to = "Region.Code")
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iGrossCapCosSubRen.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iGrossCapCosSubRen.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IInstCapPast2", argument = "NonCHP", aggregate = TRUE)
  variable <- NULL
  xq <- as.quitte(x) %>%
    select(c("period", "value", "region", "variable")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iInstCapPastNonCHP.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iInstCapPastNonCHP.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IInstCapPast2", argument = "CHP", aggregate = TRUE)
  variable <- NULL
  xq <- as.quitte(x) %>%
    select(c("period", "value", "region", "variable")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iInstCapPastCHP.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iInstCapPastCHP.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "ITotEneSupply", subtype = "Primary", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPrimProd.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPrimProd.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "OwnEnergyTransf", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "flow", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "IDataOwnEnergyTransf.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "IDataOwnEnergyTransf.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  for (z in c("Inp", "Out")) {
    x <- calcOutput(type = "ITransfProcess", flow = z, aggregate = TRUE)
    y <- calcOutput(type = "IFULLTransfProcess", flow = z, aggregate = TRUE)

    xq <- as.quitte(x) %>%
      select(c("region", "period", "sector", "variable", "value")) %>%
      pivot_wider(names_from = "period")

    yq <- as.quitte(y) %>%
      select(c("region", "period", "flow", "variable", "value")) %>%
      pivot_wider(names_from = "period")

    fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
    writeLines(fheader, con = paste0("i", z, "TransfProcess.csv"))
    write.table(xq,
      quote = FALSE,
      row.names = FALSE,
      file = paste0("i", z, "TransfProcess.csv"),
      sep = ",",
      col.names = FALSE,
      append = TRUE
    )

    fheader <- paste("dummy,dummy,dummy", paste(colnames(yq)[4:length(colnames(yq))], collapse = ","), sep = ",")
    writeLines(fheader, con = paste0("i", z, "FullTransfProcess.csv"))
    write.table(yq,
      quote = FALSE,
      row.names = FALSE,
      file = paste0("i", z, "FullTransfProcess.csv"),
      sep = ",",
      col.names = FALSE,
      append = TRUE
    )
  }

  x <- calcOutput(type = "IDataElecInd", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "period", "variable", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(x)[3:length(colnames(x))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataElecInd.csv")
  write.table(x,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataElecInd.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "ITotEneSupply", subtype = "TES", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataGrossInlCons.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataGrossInlCons.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput(type = "IMatFacPlaAvailCap", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iMatFacPlaAvailCap.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iMatFacPlaAvailCap.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput(type = "IMatrFactorData", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "dsbs", "tech", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iMatrFactorData.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iMatrFactorData.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput(type = "IDataPremScrpFac", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "dsbs", "tech", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPremScrpFac.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPremScrpFac.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput(type = "IDataScaleEndogScrap", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "dsbs", "tech", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iScaleEndogScrap.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iScaleEndogScrap.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  # Fuel price pass-through elasticity, 2-D GAMS table read by module 08 (i08PriceTransElast),
  # laid out target-fuel rows x source-fuel cols. Hand-maintained in the PROMParameters
  # madrat source; CRO rows use 0.4/0.8/0.2, biofuel BMSWAS rows use 0.6,
  # and BMSWAS itself uses 1.
  xq <- calcOutput(type = "IPriceTransElast", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("source", "target", "value")) %>%
    pivot_wider(names_from = "source", values_from = "value", values_fill = 0)
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPriceTransElast.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPriceTransElast.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  for (.f in c("iElastA.csv", "iElastNonSubElecData.csv", "iWBLShareH2Prod.csv")) {
    file.copy(file.path(getConfig("sourcefolder"), "PROMParameters", .f), .f, overwrite = TRUE)
  }

  xq <- calcOutput(type = "IDataPGScaleEndogScrap", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iScaleEndogScrapPG.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iScaleEndogScrapPG.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  xq <- calcOutput(type = "IDataCalibUsefulEnergy", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("region", "inddom", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iCalibUsefulEnergy.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iCalibUsefulEnergy.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IInvPlants", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iInvPlants.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iInvPlants.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDecomPlants", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDecomPlants.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDecomPlants.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IPriceFuelsInt", aggregate = FALSE)
  xq <- as.quitte(x) %>%
    select(c("variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPriceFuelsInt.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPriceFuelsInt.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IPriceFuelsIntBase", aggregate = FALSE)
  xq <- as.quitte(x) %>%
    select(c("variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPriceFuelsIntBase.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPriceFuelsIntBase.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "ISuppTransfers", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iSuppTransfers.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iSuppTransfers.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataGrossInlCons", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataGrossInlCons.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataGrossInlCons.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "UNFCCC_IP_CO2", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iUNFCCC_IP_CO2.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iUNFCCC_IP_CO2.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IH2Production", aggregate = FALSE)
  x <- as.quitte(x) %>%
    select(c("variable", "h2ttech", "period", "value"))
  x <- x %>% pivot_wider(names_from = "period")
  xq <- x
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iH2Production.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iH2Production.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IH2InfrCapCosts", aggregate = FALSE)
  x <- as.quitte(x) %>%
    select(c("variable", "infrastructure", "period", "value"))
  x <- x %>% pivot_wider(names_from = "period")
  xq <- x
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iH2InfrCapCosts.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iH2InfrCapCosts.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IH2Parameters", aggregate = FALSE)
  # POP is weights for aggregation, perform aggregation
  x <- toolAggregate(x, weight = POP, rel = map, from = "ISO3.Code", to = "Region.Code")
  suppressWarnings({
    x <- as.quitte(x) %>% select(c("region", "parameters", "value"))
  })
  xq <- x %>% pivot_wider(names_from = "parameters", values_from = "value")
  fheader <- paste("dummy", paste(colnames(xq)[2:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iH2Parameters.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iH2Parameters.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "ISubsiPerDemTech", aggregate = TRUE)
  suppressWarnings({
    x <- as.quitte(x) %>% select(c("region", "variable", "period", "value", "tech"))
  })
  xq <- x %>% pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iSubsiPerDemTech.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iSubsiPerDemTech.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )


  x <- calcOutput(type = "MACC", aggregate = TRUE)
  # x <- toolAggregate(x, rel = map, from = "ISO3.Code", to = "Region.Code",weight = POP)
  allVars <- getNames(x)
  baselineEmissions <- grep("_\\d+$", allVars, invert = TRUE, value = TRUE)
  missingFromRegex <- c("HFC_23", "HFC_32", "HFC_125", "HFC_43_10")
  baselineEmissions <- c(baselineEmissions, missingFromRegex)
  xbaselineEmissions <- x[, , baselineEmissions]
  macVariables <- grep("_\\d+$", allVars, value = TRUE)
  macVariables <- setdiff(macVariables, missingFromRegex)
  xMACs <- x[, , macVariables]

  xq <- as.quitte(xMACs) %>%
    select(c("region", "variable", "period", "value")) %>%
    # Separate 'variable' into 'sector' and 'cost' using Regex
    extract(variable, into = c("sector", "cost"), regex = "^(.*)_(\\d+)$", convert = TRUE) %>%
    pivot_wider(names_from = "period")

  # Reduce precision
  xq[] <- lapply(xq, function(x) {
    if (is.numeric(x)) round(x, 6) else x
  })
  fheader <- paste("country,sector", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataCh4N2OFgasesMAC.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataCh4N2OFgasesMAC.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )
  xq <- as.quitte(xbaselineEmissions) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataCh4N2OFgasesEmissions.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataCh4N2OFgasesEmissions.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "iResHeatCapFac", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "value"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iResHeatCapFac.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )


  x <- calcOutput("IFuelConsICT", aggregate = TRUE)
  suppressWarnings({
    x <- as.quitte(x) %>% select(c("region", "variable", "scenario", "value", "period"))
  })
  xq <- x %>% pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iFuelConsICT.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iFuelConsICT.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  # Common AFOLU history used by both land-use emulators. Historical values are
  # backend-independent; the GLOBIOM and MAgPIE future functions remain separate.
  xq <- calcOutput("AfoluLandCO2Hist", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("region", "emtype", "period", "value")) %>%
    pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iAfoluLandCO2Hist.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iAfoluLandCO2Hist.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  xq <- calcOutput("AfoluAgriEmisHist", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("region", "emtype", "period", "value")) %>%
    pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iAfoluAgriEmisHist.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iAfoluAgriEmisHist.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  # Land-use emulator inputs: GLOBIOM

  # BMSWAS supply curve coefficients (P = a + b*Q^c).
  # 3 key cols: GLOBIOMSCEN, region, GLOBIOMSUPPLYCOEF -> i08BmswasSupplyCoefGlobiom
  xq <- calcOutput("BmswasSupplyCoefGLOBIOM", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("ghgscen", "region", "coef", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iBmswasSupplyCoef_globiom.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iBmswasSupplyCoef_globiom.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  # BMSWAS land CO2 emission curve coefficients (Em = ea + eb*Q).
  # 4 key cols: GLOBIOMSCEN, region, EMTYPE, GLOBIOMEMISCOEF -> i08LandCO2CoefGlobiom
  xq <- calcOutput("BmswasLandEmisCoefGLOBIOM", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("ghgscen", "region", "emtype", "ecoef", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy,dummy", paste(colnames(xq)[5:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iBmswasLandEmisCoef_globiom.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iBmswasLandEmisCoef_globiom.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  # BMSWAS AFOLU agriculture CH4/N2O (Q-independent, direct values).
  # 3 key cols: GLOBIOMSCEN, region, EMTYPE -> i08AgriEmisGlobiom
  xq <- calcOutput("BmswasAgriEmisGLOBIOM", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("ghgscen", "region", "emtype", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iBmswasAgriEmis_globiom.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iBmswasAgriEmis_globiom.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  x <- calcOutput(type = "IDataCaloriesIntake", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "item", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iCaloriesIntake.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iCaloriesIntake.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataAgricultureService", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "variable", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iDataAgricultureService.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iDataAgricultureService.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataAgricultureEff", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "period", "variable", "agritech", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("IDataAgricultureEff.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iDataAgricultureEff.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  prod <- calcOutput("iProductionIS", aggregate = TRUE)
  xq <- as.quitte(prod) %>%
    select("region", "period", "dsbs", "ind_servs", "inditech", "value") %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy,dummy", paste(colnames(xq)[5:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iProductionIS.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iProductionIS.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  fuel <- calcOutput(type = "IDataFuelConsPerService", aggregate = TRUE)
  x <- fuel / prod

  global_x <- dimSums(fuel["IND", invert = T], dim = 1, na.rm = T) / dimSums(prod["IND", invert = T], dim = 1, na.rm = T)
  global_x[is.na(global_x)] <- 0

  for (reg in getRegions(x)) {
    tmp <- x[reg, , ]
    tmp[is.na(tmp)] <- global_x[1, , ][is.na(tmp)]
    x[reg, , ] <- tmp
  }

  xq <- as.quitte(x) %>%
    select(c("region", "period", "dsbs", "ind_servs", "inditech", "ef", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy,dummy,dummy", paste(colnames(xq)[6:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iDataIndustrySFC.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iDataIndustrySFC.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  fuel <- dimSums(fuel, dim = 3.4)
  xq <- as.quitte(fuel) %>%
    select(c("region", "period", "dsbs", "ind_servs", "ef", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy,dummy", paste(colnames(xq)[5:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("IDataFuelConsPerService.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("IDataFuelConsPerService.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataAgricultureTFC", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "period", "variable", "ef", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iDataAgricultureTFC.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iDataAgricultureTFC.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IDataIntensityFertiliser", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("region", "item", "period", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iDataIntensityFertiliser.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iDataIntensityFertiliser.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  # Land-use emulator inputs: MAgPIE

  # H12 BMSWAS price response -> i08BmswasPriceH12Magpie.
  xq <- calcOutput("BmswasBioPriceH12MAgPIE", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("ghgscen", "region", "pfield", "period", "value")) %>%
    pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iBmswasBioPriceH12_magpie.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iBmswasBioPriceH12_magpie.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  # MAgPIE OP39 land-use-change CO2 response, excluding indirect land CO2
  # and fire emissions, -> i08LandCO2CoefMagpie.
  xq <- calcOutput(
    "BmswasLandEmisCoefMAgPIE",
    form = "linear", aggregate = FALSE
  ) %>%
    as.quitte() %>%
    select(c("ghgscen", "region", "emtype", "ecoef", "period", "value")) %>%
    pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy,dummy,dummy", paste(colnames(xq)[5:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iBmswasLandEmisCoef_magpie.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iBmswasLandEmisCoef_magpie.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  # MAgPIE OP39 agriculture CH4/N2O responses -> i08AgriEmisCoefMagpie.
  xq <- calcOutput("BmswasAgriEmisCoefMAgPIE", aggregate = FALSE) %>%
    as.quitte() %>%
    select(c("ghgscen", "region", "emtype", "ecoef", "period", "value")) %>%
    pivot_wider(names_from = "period", values_from = "value")
  fheader <- paste("dummy,dummy,dummy,dummy", paste(colnames(xq)[5:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iBmswasAgriEmisCoef_magpie.csv")
  write.table(xq,
    quote = FALSE, row.names = FALSE,
    file = "iBmswasAgriEmisCoef_magpie.csv", sep = ",",
    col.names = FALSE, append = TRUE
  )

  xq <- calcOutput(type = "PrimaryEnergyPrice", aggregate = TRUE) %>%
    as.quitte() %>%
    select(c("period", "region", "fuel", "value")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iPrimaryEnergyPrice.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iPrimaryEnergyPrice.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IDataAgriculturePrice", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select("region", "period", "ef", "fuel", "value")
  xq <- xq[!is.na(xq[["value"]]), ] %>%
    pivot_wider(names_from = "period") # nolint
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iDataAgriculturePrice.csv")
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iDataAgriculturePrice.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput("IndustryCosts", aggregate = FALSE)
  xq <- as.quitte(x) %>%
    select(c("technology", "variable", "period", "value")) %>%
    pivot_wider(
      names_from = "period",
      values_from = "value"
    )
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = "iIndustryCosts.csv")
  write.table(
    xq,
    quote = FALSE,
    row.names = FALSE,
    file = "iIndustryCosts.csv",
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "IFuelConsNEN", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("period", "value", "region", "dsbs", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iFuelConsNEN.csv"))
  write.table(xq,
    quote = FALSE,
    row.names = FALSE,
    file = paste0("iFuelConsNEN.csv"),
    sep = ",",
    col.names = FALSE,
    append = TRUE
  )

  x <- calcOutput(type = "MaterialsTrade", aggregate = TRUE)
  xq <- as.quitte(x) %>%
    select(c("period", "value", "region", "variable", "type")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iMaterialsTrade.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iMaterialsTrade.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  x <- readSource("TRANSIENCE_IndustrialModels")
  FinalEnergyItom <- x[,,"FinalEnergyItom"]
  xq <- as.quitte(FinalEnergyItom) %>%
    select(c("period", "value", "region", "variable", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iFinalEnergyItom.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iFinalEnergyItom.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  CO2EmissionsITOM <- x[,,"CO2EmissionsITOM"]
  getItems(CO2EmissionsITOM, 3.3) <- "IS"
  xq <- as.quitte(CO2EmissionsITOM) %>%
    select(c("period", "value", "region", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iCO2EmissionsITOMIS.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iCO2EmissionsITOMIS.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  FORECAST_Industry <- readSource("FORECAST", subtype = "INDUSTRY")
  FORECAST_Industry <- FORECAST_Industry[,,"Mtoe"]
  xq <- as.quitte(FORECAST_Industry) %>%
    select(c("period", "value", "region", "variable", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iFinalEnergyForecast_Industry.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iFinalEnergyForecast_Industry.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  Non_Energy_Use_Industry <- readSource("FORECAST", subtype = "Non-Energy Use")
  Non_Energy_Use_Industry <- Non_Energy_Use_Industry[,,"Mtoe"]
  xq <- as.quitte(Non_Energy_Use_Industry) %>%
    select(c("period", "value", "region", "variable", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iFinalEnergyForecast_NEN.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iFinalEnergyForecast_NEN.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  x <- readSource("RatioTRANSIENCE_IndustrialModels", , subtype = "INDUSTRY")
  RatioItom2025 <- x[,,"RatioItom2025"]
  xq <- as.quitte(RatioItom2025) %>%
    select(c("period", "value", "region", "variable", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iRatioItom.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iRatioItom.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  RatioForecast2025 <- x[,,"RatioForecast2025"]
  xq <- as.quitte(RatioForecast2025) %>%
    select(c("period", "value", "region", "variable", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iRatioForecast.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iRatioForecast.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  RatioForecastNEN <- readSource("RatioTRANSIENCE_IndustrialModels", , subtype = "Non-Energy Use")
  xq <- as.quitte(RatioForecastNEN[,,"RatioForecast2025"]) %>%
    select(c("period", "value", "region", "variable", "ef")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy,dummy", paste(colnames(xq)[4:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iRatioForecastNEN.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iRatioForecastNEN.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  Data_Industry <- readSource("FORECAST", subtype = "INDUSTRY")
  Emissions_EnergyDemand <- Data_Industry[,,"Emissions_EnergyDemand"]
  xq <- as.quitte(Emissions_EnergyDemand) %>%
    select(c("period", "value", "region", "variable")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iCO2EmissionsFORECASTEnergyDemand.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iCO2EmissionsFORECASTEnergyDemand.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  Emissions_Industrial_Processes <- Data_Industry[,,"Emissions_Industrial_Processes"]
  xq <- as.quitte(Emissions_Industrial_Processes) %>%
    select(c("period", "value", "region", "variable")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iCO2EmissionsFORECAST_Industrial_Processes.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iCO2EmissionsFORECAST_Industrial_Processes.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  Emissions_Carbon_Balance <- Data_Industry[,,"Emissions_Carbon_Balance"]
  xq <- as.quitte(Emissions_Carbon_Balance) %>%
    select(c("period", "value", "region", "variable")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iCO2EmissionsFORECAST_Carbon_Balance.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iCO2EmissionsFORECAST_Carbon_Balance.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  Production_Forecast <- Data_Industry[,,"Production_Forecast"]
  xq <- as.quitte(Production_Forecast) %>%
    select(c("period", "value", "region", "variable")) %>%
    pivot_wider(names_from = "period")
  fheader <- paste("dummy,dummy", paste(colnames(xq)[3:length(colnames(xq))], collapse = ","), sep = ",")
  writeLines(fheader, con = paste0("iProduction_Forecast.csv"))
  write.table(xq,
              quote = FALSE,
              row.names = FALSE,
              file = paste0("iProduction_Forecast.csv"),
              sep = ",",
              col.names = FALSE,
              append = TRUE
  )
  
  
  return(list(
    x = x,
    weight = NULL,
    unit = "various",
    description = "OPENPROM input data"
  ))
}
