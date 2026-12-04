#' fullVALIDATION_ADB
#'
#' Read data from EMBER and IRENA convert it to a mrprom mif
#' file so to compare output mif file with OPEN-PROM output.
#'
#' @return The mif file
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- retrieveData("VALIDATION_ADB", puc=F, renv=F, regionmapping = "regionmappingADB.csv", dev=dev)
#' }
#'
#' @importFrom quitte as.quitte write.mif
#' @importFrom dplyr select filter %>% left_join mutate across group_by
#' @importFrom tidyr separate_rows separate_longer_delim separate_wider_delim drop_na
#' @importFrom stringr str_remove str_remove_all
#' @importFrom utils  read.csv
#' @export

fullVALIDATION_ADB <- function() {
  
  # Read regional mapping
  rmap <- toolGetMapping(("regionmappingADB.csv"), "regional", where = "mrprom")
  
  horizon <-c(2010:2100)
  
  fStartHorizon <- toolReadEvalGlobal(system.file(file.path("extdata", "main.gms"), package = "mrprom"))["fStartHorizon"]
  
  ######### Ember Capacity
  
  rename_EF <- c(
    "HCL" = "Coal",
    "GDO" = "Oil",
    "OLQ" = "Biofuels",
    "RFO" = "Oil",
    "KRS" = "Oil",
    "BGDO" = "Biofuels",
    "LPG" = "Oil",
    "NGS" = "Gas",
    "OGS" = "Gas",
    "BMSWAS" = "Biofuels",
    "NUC" = "Nuclear",
    "HYD" = "Hydro",
    "WND" = "Wind",
    "SOL" = "Solar",
    "GEO" = "Geothermal and other renewable sources",
    "CRO" = "Oil",
    "GSL" = "Oil",
    "BGSL" = "Biofuels",
    "BKRS" = "Biofuels"
  )
  
  df_rename_EF <- data.frame(
    Code = names(rename_EF),
    Fuel = as.vector(rename_EF),
    stringsAsFactors = FALSE
  )
  
  EmberCapacity <- getEmberCap() %>%
    as.quitte() %>%
    select(c("region", "variable", "period", "value"))
  
  EmberCapacity <- as.quitte(EmberCapacity) %>% as.magpie()
  
  PGALLtoEF <- toolGetMapping(name = "PGALLtoEF.csv",
                              type = "blabla_export",
                              where = "mrprom")
  
  PGALLtoEF <- PGALLtoEF[PGALLtoEF[,"PGALL"] %in% intersect(getItems(EmberCapacity,3),PGALLtoEF[,1]),]
  
  EmberCapacity <- toolAggregate(EmberCapacity, dim = 3, rel = PGALLtoEF, from = "PGALL", to = "EF")
  EmberCapacity <- toolAggregate(EmberCapacity, dim = 3, rel = df_rename_EF, from = "Code", to = "Fuel")
  
  getItems(EmberCapacity, 3) <- paste0("Capacity|Electricity","|", getItems(EmberCapacity, 3))
  
  years_in_horizon <-  horizon[horizon %in% getYears(EmberCapacity, as.integer = TRUE)]
  
  # aggregation
  EmberCapacity[is.na(EmberCapacity)] <- 0
  EmberCapacity <- toolAggregate(EmberCapacity, rel = rmap)
  
  EmberCapacity_GLO <- dimSums(EmberCapacity, 1)
  getItems(EmberCapacity_GLO, 1) <- "World"
  EmberCapacity <- mbind(EmberCapacity, EmberCapacity_GLO)
  
  EmberCapacity_total <- dimSums(EmberCapacity, 3)
  getItems(EmberCapacity_total, 3) <- "Capacity|Electricity"
  EmberCapacity <- mbind(EmberCapacity, EmberCapacity_total)
  
  # write data in mif file
  write.report(EmberCapacity[, years_in_horizon, ],file = "reporting.mif", model = "EmberCapacity", unit = "GW", append = TRUE, scenario = "historical")
  
  ################
  
  ######### EmberSE
  
  rename_EF <- c(
    "HCL" = "Coal",
    "GDO" = "Oil",
    "OLQ" = "Biofuels",
    "RFO" = "Oil",
    "KRS" = "Oil",
    "BGDO" = "Biofuels",
    "LPG" = "Oil",
    "NGS" = "Gas",
    "OGS" = "Gas",
    "BMSWAS" = "Biofuels",
    "NUC" = "Nuclear",
    "HYD" = "Hydro",
    "WND" = "Wind",
    "SOL" = "Solar",
    "GEO" = "Geothermal and other renewable sources",
    "CRO" = "Oil",
    "GSL" = "Oil",
    "BGSL" = "Biofuels",
    "BKRS" = "Biofuels"
  )
  
  df_rename_EF <- data.frame(
    Code = names(rename_EF),
    Fuel = as.vector(rename_EF),
    stringsAsFactors = FALSE
  )
  
  EmberSE <- getEmberProdElec() %>%
    as.quitte() %>%
    select(c("region", "variable", "period", "value"))
  
  EmberSE <- as.quitte(EmberSE) %>% as.magpie()
  
  PGALLtoEF <- toolGetMapping(name = "PGALLtoEF.csv",
                              type = "blabla_export",
                              where = "mrprom")
  
  PGALLtoEF <- PGALLtoEF[PGALLtoEF[,"PGALL"] %in% intersect(getItems(EmberSE,3),PGALLtoEF[,1]),]
  
  EmberSE <- toolAggregate(EmberSE, dim = 3, rel = PGALLtoEF, from = "PGALL", to = "EF")
  EmberSE <- toolAggregate(EmberSE, dim = 3, rel = df_rename_EF, from = "Code", to = "Fuel")
  
  getItems(EmberSE, 3) <- paste0("Secondary Energy|Electricity","|", getItems(EmberSE, 3))
  
  years_in_horizon <-  horizon[horizon %in% getYears(EmberSE, as.integer = TRUE)]
  
  # aggregation
  EmberSE[is.na(EmberSE)] <- 0
  EmberSE <- toolAggregate(EmberSE, rel = rmap)
  
  EmberSE_GLO <- dimSums(EmberSE, 1)
  getItems(EmberSE_GLO, 1) <- "World"
  EmberSE <- mbind(EmberSE, EmberSE_GLO)
  
  EmberSE_total <- dimSums(EmberSE, 3)
  getItems(EmberSE_total, 3) <- "Secondary Energy|Electricity"
  EmberSE <- mbind(EmberSE, EmberSE_total)
  
  # write data in mif file
  write.report(EmberSE[, years_in_horizon, ],file = "reporting.mif", model = "EmberSE", unit = "TWh", append = TRUE, scenario = "historical")
  
  ################
  
  # Pik emissions
  pik <- readSource("PIK", convert = TRUE)
  pik_GLO <- readSource("PIK", convert = FALSE)
  #take "Energy","Industrial Processes and Product Use",
  #"Agriculture",
  #"Other","Waste"
  pik <- pik[,,"MtCO2.CO2"][,,setdiff(getItems(pik,3.1), "Total excluding LULUCF")]
  pik <- dimSums(pik, 3, na.rm = TRUE)
  getItems(pik, 3) <- paste0("Emissions|CO2")
  
  # aggregation
  pik[is.na(pik)] <- 0
  pik <- toolAggregate(pik, rel = rmap)
  
  pik <- as.quitte(pik) %>%
    interpolate_missing_periods(period = getYears(pik,as.integer=TRUE)[1]:getYears(pik,as.integer=TRUE)[length(getYears(pik))], expand.values = TRUE)
  
  pik <- as.quitte(pik) %>% as.magpie()
  years_in_horizon <-  horizon[horizon %in% getYears(pik, as.integer = TRUE)]
  
  pik_GLO <- pik_GLO["WORLD",,]
  getItems(pik_GLO, 1) <- "World"
  pik_GLO <- pik_GLO[,,"MtCO2.CO2"][,,setdiff(getItems(pik_GLO,3.1), "Total excluding LULUCF")]
  pik_GLO <- dimSums(pik_GLO, 3, na.rm = TRUE)
  getItems(pik_GLO, 3) <- paste0("Emissions|CO2")
  
  # aggregation
  pik_GLO[is.na(pik_GLO)] <- 0
  
  pik_GLO <- as.quitte(pik_GLO) %>%
    interpolate_missing_periods(period = getYears(pik_GLO,as.integer=TRUE)[1]:getYears(pik_GLO,as.integer=TRUE)[length(getYears(pik_GLO))], expand.values = TRUE)
  
  pik_GLO <- as.quitte(pik_GLO) %>% as.magpie()
  years_in_horizon <-  horizon[horizon %in% getYears(pik_GLO, as.integer = TRUE)]
  
  pik <- mbind(pik, pik_GLO)
  
  # write data in mif file
  write.report(pik[, years_in_horizon, ], file = "reporting.mif", model = "PIK", unit = "Mt CO2/yr", append = TRUE, scenario = "historical")
  
 #########################
  # EDGAR emissions
  co2_edgar <- readSource("EDGAR", convert = TRUE)
  co2_edgar[is.na(co2_edgar)] <- 0
  getItems(co2_edgar, 3) <- paste0("Emissions|CO2-(w/o bunkers)")
  
  co2_edgar <- as.quitte(co2_edgar) %>%
    interpolate_missing_periods(period = getYears(co2_edgar,as.integer=TRUE)[1]:getYears(co2_edgar,as.integer=TRUE)[length(getYears(co2_edgar))], expand.values = TRUE)
  
  co2_edgar <- as.quitte(co2_edgar) %>% as.magpie()
  years_in_horizon <-  horizon[horizon %in% getYears(co2_edgar, as.integer = TRUE)]
  
  co2_edgar <- toolAggregate(co2_edgar, rel = rmap)
  
  co2_edgar_GLO <- dimSums(co2_edgar, 1)
  getItems(co2_edgar_GLO, 1) <- "World"
  co2_edgar_GLO <- mbind(co2_edgar, co2_edgar_GLO)
  
  write.report(co2_edgar_GLO[, years_in_horizon, ], file = "reporting.mif", model = "EDGAR", unit = "Mt CO2/yr", append=TRUE, scenario = "historical")
  #########################
  # EDGAR emissions
  co2eq_edgar_init <- readSource("EDGAR2", subtype = "GHG_totals_by_country", convert = TRUE)
  co2eq_edgar_init[is.na(co2eq_edgar_init)] <- 0
  co2eq_edgar <- dimSums(co2eq_edgar_init, 3)
  getItems(co2eq_edgar, 3) <- paste0("Emissions|Kyoto Gases-(w/o bunkers)")
  
  co2eq_edgar <- as.quitte(co2eq_edgar) %>%
    interpolate_missing_periods(period = getYears(co2eq_edgar,as.integer=TRUE)[1]:getYears(co2eq_edgar,as.integer=TRUE)[length(getYears(co2eq_edgar))], expand.values = TRUE)
  
  co2eq_edgar <- as.quitte(co2eq_edgar) %>% as.magpie()
  years_in_horizon <-  horizon[horizon %in% getYears(co2eq_edgar, as.integer = TRUE)]
  
  co2eq_edgar <- toolAggregate(co2eq_edgar, rel = rmap)
  
  co2eq_edgar_GLO <- dimSums(co2eq_edgar, 1)
  getItems(co2eq_edgar_GLO, 1) <- "World"
  co2eq_edgar_GLO <- mbind(co2eq_edgar, co2eq_edgar_GLO)
  
  write.report(co2eq_edgar_GLO[, years_in_horizon, ], file = "reporting.mif", model = "EDGAR", unit = "Mt CO2-equiv/yr", append=TRUE, scenario = "historical")
  #########################
  # Climate watch CO2 emissions
  climateWatch <- readSource("ClimateWatch", convert = TRUE)
  climateWatchGLO <- readSource("ClimateWatch", convert = FALSE)
  climateWatch[is.na(climateWatch)] <- 0
  
  #take only "Energy" and "Industrial Processes and Product Use"
  climateWatch <- climateWatch[ , ,c("Energy.MtCO₂e.CO2", "Industrial Processes.MtCO₂e.CO2")]
  climateWatch <- dimSums(climateWatch, 3, na.rm = TRUE)
  getItems(climateWatch, 3) <- paste0("Emissions|CO2|Energy and Industrial Processes")
  
  climateWatch <- as.quitte(climateWatch) %>%
    interpolate_missing_periods(period = getYears(climateWatch,as.integer=TRUE)[1]:getYears(climateWatch,as.integer=TRUE)[length(getYears(climateWatch))], expand.values = TRUE)
  
  climateWatch <- as.quitte(climateWatch) %>% as.magpie()
  years_in_horizon <-  horizon[horizon %in% getYears(climateWatch, as.integer = TRUE)]
  
  climateWatch <- toolAggregate(climateWatch, rel = rmap)
  
  climateWatchGLO <- climateWatchGLO["GLO" , ,c("Energy.MtCO₂e.CO2", "Industrial Processes.MtCO₂e.CO2")]
  climateWatchGLO <- dimSums(climateWatchGLO, 3, na.rm = TRUE)
  getItems(climateWatchGLO, 3) <- paste0("Emissions|CO2|Energy and Industrial Processes")
  getItems(climateWatchGLO, 1) <- ("World")
  
  climateWatchGLO <- mbind(climateWatch, climateWatchGLO)
  
  write.report(climateWatchGLO[, years_in_horizon, ], file = "reporting.mif", model = "ClimateWatch", unit = "Mt CO2/yr", append=TRUE, scenario = "historical")
  
  #########################
  dataIEA <- readSource("IEA2025", subset = c("TFC", "TOTIND", "TOTTRANS"))
  dataIEAworld <- readSource("IEA2025", subset = c("TFC", "TOTIND", "TOTTRANS"), convert = FALSE)[,getYears(dataIEA),]
  dataIEAworld <- dataIEAworld["WORLD",,]
  dataIEA <- mbind(dataIEA, dataIEAworld)
  dataIEA <- dataIEA[,,"KTOE"]
  years_in_horizon <-  horizon[horizon %in% getYears(dataIEA, as.integer = TRUE)]
  dataIEA <- dataIEA[,years_in_horizon,]
  dataIEA <- dataIEA[,,"TOTAL"]
  dataIEA <- collapseDim(dataIEA ,3.1)
  dataIEA <- collapseDim(dataIEA ,3.1)
  dataIEA <- dataIEA / 1000 #to Mtoe
  dataIEA[is.na(dataIEA)] <- 0
  dataIEA_world <- dataIEA["WORLD",,]
  
  dataIEA <- dataIEA[getRegions(dataIEA)[getRegions(dataIEA) %in% as.character(getISOlist())], , ]
  
  # aggregation
  dataIEA <- toolAggregate(dataIEA, rel = rmap)
  #add world
  getItems(dataIEA_world, 1) <- "World"
  dataIEA <- mbind(dataIEA, dataIEA_world)
  
  getItems(dataIEA, 3) <- c("Final Energy", "Final Energy|Industry", "Final Energy|Transportation")
  
  # write data in mif file
  write.report(dataIEA,file = "reporting.mif", model = "IEA_CONS_TOTAL", unit = "Mtoe", append = TRUE, scenario = "historical")
  #############################################
  
  #########################
  ELOUTPUT <- readSource("IEA2025", subset = c("ELOUTPUT"))
  ELOUTPUTworld <- readSource("IEA2025", subset = c("ELOUTPUT"), convert = FALSE)[,getYears(ELOUTPUT),]
  ELOUTPUTworld <- ELOUTPUTworld["WORLD",,]
  ELOUTPUT <- mbind(ELOUTPUT, ELOUTPUTworld)
  ELOUTPUT <- ELOUTPUT[,,"GWH"]
  years_in_horizon <-  horizon[horizon %in% getYears(ELOUTPUT, as.integer = TRUE)]
  ELOUTPUT <- ELOUTPUT[,years_in_horizon,]
  ELOUTPUT <- ELOUTPUT[,,"TOTAL"]
  ELOUTPUT <- collapseDim(ELOUTPUT ,3.1)
  ELOUTPUT <- collapseDim(ELOUTPUT ,3.1)
  ELOUTPUT <- ELOUTPUT / 1000 #to TWh
  ELOUTPUT[is.na(ELOUTPUT)] <- 0
  ELOUTPUTworld <- ELOUTPUT["WORLD",,]
  
  ELOUTPUT <- ELOUTPUT[getRegions(ELOUTPUT)[getRegions(ELOUTPUT) %in% as.character(getISOlist())], , ]
  
  ELOUTPUT_249 <- ELOUTPUT
  
  # aggregation
  ELOUTPUT <- toolAggregate(ELOUTPUT, rel = rmap)
  
  #add world
  getItems(ELOUTPUTworld, 1) <- "World"
  ELOUTPUT <- mbind(ELOUTPUT, ELOUTPUTworld)
  
  getItems(ELOUTPUT, 3) <- c("Secondary Energy|Electricity")
  
  # write data in mif file
  write.report(ELOUTPUT,file = "reporting.mif", model = "IEA_ELOUTPUT_TOTAL", unit = "TWh", append = TRUE, scenario = "historical")
  #############################################
  
  ######################### FINAL ENERGY PER SUBSECTOR
  sbsIEAtoPROM <- toolGetMapping(
    name = "prom-iea-sbs.csv",
    type = "sectoral",
    where = "mrprom"
  ) %>%
    separate_rows(c("IEA", "OPEN.PROM"), sep = ",") %>%
    rename(flow = IEA)
  
  sbsIEAtoPROM <- sbsIEAtoPROM[!(sbsIEAtoPROM[["flow"]] %in% c("ROAD", "RAIL", "DOMESNAV")),]
  
  dataFuelCons <- readSource("IEA2025", subset = unique(sbsIEAtoPROM$flow))
  dataFuelConsworld <- readSource("IEA2025", subset = unique(sbsIEAtoPROM$flow), convert = FALSE)[,getYears(dataFuelCons),]
  
  dataFuelConsworld <- dataFuelConsworld["WORLD",,]
  dataFuelCons <- mbind(dataFuelCons, dataFuelConsworld)
  dataFuelCons <- dataFuelCons[,,"KTOE"]
  years_in_horizon <-  horizon[horizon %in% getYears(dataFuelCons, as.integer = TRUE)]
  dataFuelCons <- dataFuelCons[,years_in_horizon,]
  dataFuelCons <- dataFuelCons[,,"TOTAL"]
  dataFuelCons <- collapseDim(dataFuelCons ,3.1)
  dataFuelCons <- collapseDim(dataFuelCons ,3.1)
  dataFuelCons <- dataFuelCons / 1000 #to Mtoe
  dataFuelCons[is.na(dataFuelCons)] <- 0
  dataFuelConsworld <- dataFuelCons["WORLD",,]
  
  dataFuelCons <- dataFuelCons[getRegions(dataFuelCons)[getRegions(dataFuelCons) %in% as.character(getISOlist())], , ]
  
  # aggregation
  dataFuelCons <- toolAggregate(dataFuelCons, rel = rmap)
  #add world
  getItems(dataFuelConsworld, 1) <- "World"
  dataFuelCons <- mbind(dataFuelCons, dataFuelConsworld)
  
  # change names
  dataFuelCons <- toolAggregate(dataFuelCons, rel = sbsIEAtoPROM, dim = 3, from = "flow", to = "OPEN.PROM")
  
  dataFuelCons_INDSE <- dataFuelCons[,,c("IS","NF","CH","BM","PP","FD","EN","TX","OE","OI")]
  dataFuelCons_DOMSE <- dataFuelCons[,,c("SE", "AG", "HOU")]
  dataFuelCons_NENSE <- dataFuelCons[,,c("NEN","PCH")]
  dataFuelCons_BU <- dataFuelCons[,,c("BMAR", "BAV")]
  dataFuelCons_BU <- dimSums(dataFuelCons_BU, 3)
  dataFuelCons_TRANSE <- dataFuelCons[,,c("PA")]
  
  getItems(dataFuelCons_INDSE, 3) <- paste0("Final Energy|Industry|", c("Iron and Steel","Non Ferrous Metals","Chemicals",
                                                                        "Non Metallic Minerals","Paper and Pulp","Food Drink and Tobacco","Engineering","Textiles","Ore Extraction","Other Industrial sectors"))
  getItems(dataFuelCons_TRANSE, 3) <- paste0("Final Energy|Transportation|", "Passenger Transport - Aviation")
  getItems(dataFuelCons_DOMSE, 3) <- paste0("Final Energy|", c('Commercial', 'Agriculture, Fishing, Forestry', 'Residential'))
  getItems(dataFuelCons_NENSE, 3) <- paste0("Final Energy|Non-Energy Use|", c('Other Non Energy Uses','Petrochemicals Industry'))
  getItems(dataFuelCons_BU, 3) <- paste0("Final Energy|Bunkers")
  
  dataFuelCons <- mbind(dataFuelCons_INDSE, dataFuelCons_TRANSE, dataFuelCons_DOMSE, dataFuelCons_NENSE, dataFuelCons_BU)
  
  # write data in mif file
  write.report(dataFuelCons,file = "reporting.mif", model = "IEA_CONS_TOTAL", unit = "Mtoe", append = TRUE, scenario = "historical")
  #############################################
  
  IEA_WEO <- readSource("IEA_WEO_2025_ExtendedData", subtype = "IEA_WEO_2025_ExtendedData", convert = FALSE)
  Historical <- IEA_WEO[,c(2010,2015,2023,2024),"Historical"][,,"Total"]
  Current <- IEA_WEO[,c(2035,2040,2045,2050),"Current Policies Scenario"][,,"Total"]
  Current <- collapseDim(Current ,3.2)
  Historical <- collapseDim(Historical ,3.2)
  IEA_WEO <- mbind(Historical, Current)
  
  IEA_WEO <- IEA_WEO[,as.numeric(getYears(IEA_WEO, as.integer = TRUE)) > 2022,]
  
  IEA_WEO <- as.quitte(IEA_WEO) %>%
    interpolate_missing_periods(period = 2023:2050, expand.values = TRUE)
  
  WEO_region_map <- toolGetMapping(
    name = "WEO_region_map.csv",
    type = "regional",
    where = "mrprom"
  )
  
  IEA_WEO <- as.quitte(IEA_WEO) %>% as.magpie()
  
  IEA_WEO <- IEA_WEO[unique(WEO_region_map[["Region"]]),,]
  
  IEA_WEO_249 <- toolAggregate(IEA_WEO, dim = 1, rel = WEO_region_map, from = "Region", to = "ISO3.Code")
  
  #find trend, period-to-period relative change (growth rate)
  IEA_WEO_249 <- as.quitte(IEA_WEO_249) %>%
    arrange(region, variable, period, category) %>%
    group_by(region, variable, category) %>%
    mutate(
      base_2023 = value[period == 2023][1],                # store 2023 value
      value = if_else(
        period >= 2024,
        (value - base_2023) / base_2023,                  # growth rate relative to 2023
        value                                             # historical values unchanged
      )
    ) %>%
    ungroup() %>%
    select(-base_2023)
  
  IEA_WEO_249 <- select(IEA_WEO_249, c("region", "variable", "unit", "period", "category", "value"))
  
  IEA_WEO_249 <- as.quitte(IEA_WEO_249) %>% as.magpie()
  
  IEA_WEO_249 <- IEA_WEO_249[,as.numeric(getYears(IEA_WEO_249, as.integer = TRUE)) > 2023,]
  
  Industry <- IEA_WEO_249[,,"Industry"][,,"PJ"]
  getItems(Industry, 3) <- "Final Energy|Industry"
  names(dimnames(Industry))[3] <- "variable"
  Industry <- as.quitte(Industry)
  
  Transportation <- IEA_WEO_249[,,"Transport"][,,"PJ"]
  getItems(Transportation, 3) <- "Final Energy|Transportation"
  names(dimnames(Transportation))[3] <- "variable"
  Transportation <- as.quitte(Transportation)
  
  FE <- IEA_WEO_249[,,"Total final consumption"][,,"PJ"]
  getItems(FE, 3) <- "Final Energy"
  names(dimnames(FE))[3] <- "variable"
  FE <- as.quitte(FE)
  
  INDSE <- calcOutput(type = "IFuelCons2", subtype = "INDSE", aggregate = FALSE)
  INDSE <- dimSums(INDSE, 3)
  getItems(INDSE, 3) <- "Final Energy|Industry"
  names(dimnames(INDSE))[3] <- "variable"
  INDSE <- as.quitte(INDSE)
  
  TRANSE <- calcOutput(type = "IFuelCons2", subtype = "TRANSE", aggregate = FALSE)
  TRANSE <- dimSums(TRANSE, 3)
  getItems(TRANSE, 3) <- "Final Energy|Transportation"
  names(dimnames(TRANSE))[3] <- "variable"
  TRANSE <- as.quitte(TRANSE)
  
  ALL_FE <- calcOutput(type = "IFuelCons2", subtype = "ALL", aggregate = FALSE)
  ALL_FE[ALL_FE<0] <- - ALL_FE[ALL_FE<0] # some countries has negative duo to BU
  ALL_FE <- dimSums(ALL_FE, 3)
  getItems(ALL_FE, 3) <- "Final Energy"
  names(dimnames(ALL_FE))[3] <- "variable"
  ALL_FE <- as.quitte(ALL_FE)
  
  df <- rbind(INDSE, Industry, TRANSE, Transportation, FE, ALL_FE)
  
  dataIEA <- df %>%
    arrange(region, variable, period) %>%
    group_by(region, variable) %>%
    mutate(
      base_2023 = value[period == 2023][1],            # get 2023 value per group
      value = if_else(
        period >= 2024,
        base_2023 * (1 + value),                      # apply growth relative to 2023
        value                                         # keep historical as-is
      )
    ) %>%
    ungroup() %>%
    select(-base_2023)
  
  dataIEA <- as.quitte(dataIEA) %>% as.magpie()
  dataIEA <- dataIEA[,as.numeric(getYears(dataIEA, as.integer = TRUE)) > 2023,]
  
  dataIEA[is.na(dataIEA)] <- 0
  
  dataIEA <- toolAggregate(dataIEA, rel = rmap)
  
  # write data in mif file
  write.report(dataIEA,file = "reporting.mif", model = "IEA_Energy_Projections_Balances", unit = "Mtoe", append = TRUE, scenario = "Validation")
  
  SE <- IEA_WEO_249[,,"Electricity generation"][,,"TWh"]
  getItems(SE, 3) <- "Secondary Energy|Electricity"
  names(dimnames(SE))[3] <- "variable"
  SE <- as.quitte(SE)
  
  ElecProd <- calcOutput(type = "IDataElecProd", mode = "Total", aggregate = FALSE) / 1000
  ElecProd <- dimSums(ElecProd, 3)
  getItems(ElecProd, 3) <- "Secondary Energy|Electricity"
  names(dimnames(ElecProd))[3] <- "variable"
  ElecProd <- as.quitte(ElecProd)
  
  ElecProd <- calcOutput(type = "IDataElecProd", mode = "Total", aggregate = FALSE) / 1000
  ElecProd <- dimSums(ElecProd, 3)
  getItems(ElecProd, 3) <- "Secondary Energy|Electricity"
  names(dimnames(ElecProd))[3] <- "variable"
  ElecProd <- as.quitte(ElecProd)
  
  # ELOUTPUT_249 calculated from Total SE of IEA in the previous step
  getItems(ELOUTPUT_249, 3) <- "Secondary Energy|Electricity"
  names(dimnames(ELOUTPUT_249))[3] <- "variable"
  ELOUTPUT_249 <- as.quitte(ELOUTPUT_249)
  
  df <- rbind(SE, ELOUTPUT_249)
  
  dataIEA <- df %>%
    arrange(region, variable, period) %>%
    group_by(region, variable) %>%
    mutate(
      base_2023 = value[period == 2023][1],            # get 2023 value per group
      value = if_else(
        period >= 2024,
        base_2023 * (1 + value),                      # apply growth relative to 2023
        value                                         # keep historical as-is
      )
    ) %>%
    ungroup() %>%
    select(-base_2023)
  
  dataIEA <- as.quitte(dataIEA) %>% as.magpie()
  dataIEA <- dataIEA[,as.numeric(getYears(dataIEA, as.integer = TRUE)) > 2023,]
  
  dataIEA[is.na(dataIEA)] <- 0
  
  dataIEA <- toolAggregate(dataIEA, rel = rmap)
  
  # write data in mif file
  write.report(dataIEA ,file = "reporting.mif", model = "IEA_Energy_Projections_Balances", unit = "TWh", append = TRUE, scenario = "Validation")
  
  #############  co2 from 2022
  IEA_WEO <- readSource("IEA_WEO_2025_ExtendedData", subtype = "IEA_WEO_2025_ExtendedData", convert = FALSE)
  Historical <- IEA_WEO[,c(2010,2015,2023,2024),"Historical"][,,"Total"]
  Current <- IEA_WEO[,c(2035,2040,2045,2050),"Current Policies Scenario"][,,"Total"]
  Current <- collapseDim(Current ,3.2)
  Historical <- collapseDim(Historical ,3.2)
  IEA_WEO <- mbind(Historical, Current)
  
  IEA_WEO <- IEA_WEO[,as.numeric(getYears(IEA_WEO, as.integer = TRUE)) > 2021,]
  
  IEA_WEO <- as.quitte(IEA_WEO) %>%
    interpolate_missing_periods(period = 2022:2050, expand.values = TRUE)
  
  IEA_WEO <- as.quitte(IEA_WEO) %>% as.magpie()
  
  IEA_WEO <- IEA_WEO[unique(WEO_region_map[["Region"]]),,]
  
  IEA_WEO_249_2023 <- toolAggregate(IEA_WEO, dim = 1, rel = WEO_region_map, from = "Region", to = "ISO3.Code")
  
  #find trend, period-to-period relative change (growth rate)
  IEA_WEO_249_2023 <- as.quitte(IEA_WEO_249_2023) %>%
    arrange(region, variable, period, category) %>%
    group_by(region, variable, category) %>%
    mutate(
      base_2022 = value[period == 2022][1],                # store 2022 value
      value = if_else(
        period >= 2023,
        (value - base_2022) / base_2022,                  # growth rate relative to 2022
        value                                             # historical values unchanged
      )
    ) %>%
    ungroup() %>%
    select(-base_2022)
  
  IEA_WEO_249_2023 <- select(IEA_WEO_249_2023, c("region", "variable", "unit", "period", "category", "value"))
  
  IEA_WEO_249_2023 <- as.quitte(IEA_WEO_249_2023) %>% as.magpie()
  
  CO2 <- IEA_WEO_249_2023[,,"Total final consumption"][,,"Mt CO2"]
  CO2 <- CO2[,as.numeric(getYears(IEA_WEO, as.integer = TRUE)) > 2022,]
  getItems(CO2, 3) <- "Emissions|CO2"
  names(dimnames(CO2))[3] <- "variable"
  CO2 <- as.quitte(CO2)
  
  EDGAR <- readSource("EDGAR", convert = TRUE)
  EDGAR <- dimSums(EDGAR, 3)
  getItems(EDGAR, 3) <- "Emissions|CO2"
  names(dimnames(EDGAR))[3] <- "variable"
  EDGAR <- as.quitte(EDGAR)
  
  df <- rbind(CO2, EDGAR)
  
  dataIEA <- df %>%
    arrange(region, variable, period) %>%
    group_by(region, variable) %>%
    mutate(
      base_2022 = value[period == 2022][1],            # get 2023 value per group
      value = if_else(
        period >= 2023,
        base_2022 * (1 + value),                      # apply growth relative to 2023
        value                                         # keep historical as-is
      )
    ) %>%
    ungroup() %>%
    select(-base_2022)
  
  dataIEA <- as.quitte(dataIEA) %>% as.magpie()
  dataIEA <- dataIEA[,as.numeric(getYears(dataIEA, as.integer = TRUE)) > 2022,]
  
  dataIEA[is.na(dataIEA)] <- 0
  
  dataIEA <- toolAggregate(dataIEA, rel = rmap)
  
  # write data in mif file
  write.report(dataIEA,file = "reporting.mif", model = "IEA_Energy_Projections_and_EDGAR", unit = "Mt CO2/yr", append = TRUE, scenario = "Validation")

  # Targets
  
  a <- readSource("TSharesINDSE", subtype = "PrimesProjections")
  b <- readSource("TSharesINDSE", subtype = "IEAProjections")
  
  INDSE <- toolGetMapping(paste0("INDSE", ".csv"),
                          type = "blabla_export",
                          where = "mrprom")
  
  indse_res <- mbind(a, b)
  
  DSBS <- toolGetMapping("DSBS.csv",
                         type = "blabla_export",
                         where = "mrprom"
  )
  
  DSBS_indse <- intersect(getItems(indse_res,3),DSBS[,"DSBS"])
  DSBS_indse <- DSBS[DSBS[,1] %in% DSBS_indse,]
  
  indse_res <- toolAggregate(indse_res, dim = 3, rel = DSBS_indse, from = "DSBS", to = "DESCRIPTION")
  
  INDSE <- DSBS[DSBS[,1] %in% INDSE[,1],]
  
  targets_indse <- indse_res[,,INDSE[,2]]
  
  getItems(targets_indse,3) <- paste0("Final Energy|Industry|", getItems(targets_indse,3))
  
  targets_Non_Energy <- indse_res[,,c("Petrochemicals Industry", "Other Non Energy Uses")]
  
  getItems(targets_Non_Energy,3) <- paste0("Final Energy|Non-Energy Use|",getItems(targets_Non_Energy,3))
  
  targets_indseTotal <- dimSums(targets_indse, 3)
  getItems(targets_indseTotal,3) <- paste0("Final Energy|Industry", getItems(targets_indseTotal,3))
  
  targets_Non_EnergyTotal <- dimSums(targets_Non_Energy, 3)
  getItems(targets_Non_EnergyTotal,3) <- paste0("Final Energy|Non-Energy Use", getItems(targets_Non_EnergyTotal,3))
  
  targets_indse_Non_Energy <- mbind(targets_indse, targets_Non_Energy, targets_indseTotal, targets_Non_EnergyTotal)
  
  domse_targets <- readSource("TDOMSEshareproj", subtype = "Projections")
  
  DSBS <- toolGetMapping("DSBS.csv",
                         type = "blabla_export",
                         where = "mrprom"
  )
  
  
  DOMSE <- toolGetMapping(paste0("DOMSE", ".csv"),
                          type = "blabla_export",
                          where = "mrprom")
  
  DSBS_DOMSE <- intersect(getItems(domse_targets,3),DSBS[,"DSBS"])
  DSBS_DOMSE <- DSBS[DSBS[,1] %in% DSBS_DOMSE,]
  
  domse_targets <- toolAggregate(domse_targets, dim = 3, rel = DSBS_DOMSE, from = "DSBS", to = "DESCRIPTION")
  
  getItems(domse_targets,3) <- paste0("Final Energy|",getItems(domse_targets,3))
  
  targets <- mbind(targets_indse_Non_Energy, domse_targets)
  
  targetsGLO <- dimSums(targets, 1)
  getItems(targetsGLO, 1) <- "World"
  targets <- mbind(targets, targetsGLO)
  
  years_in_horizon <-  horizon[horizon %in% getYears(targets, as.integer = TRUE)]
  
  # write data in mif file
  write.report(targets[, years_in_horizon, ], file = "reporting.mif", model = "Targets", unit = "Mtoe", append = TRUE, scenario = "historical")
  
  ########## Targets ElecProduction
  TProdElecfuel <- calcOutput("TProdElec", aggregate = FALSE)
  
  TProdElec <- dimSums(TProdElecfuel, 3)
  
  getItems(TProdElec, 3) <- paste0("Secondary Energy|Electricity")
  
  mapProdElec <- data.frame(
    OPEN_PROM = c(
      "Biofuels", "Coal", "Gas", "Hydro", "Nuclear", "Oil",
      "Geothermal and other renewable sources", "Solar", "Wind", "Coal", "Solar", "Hydro", "Wind"
    ),
    ProdElec = c(
      "ATHBMSWAS", "ATHCOAL", "ATHGAS", "PGLHYD", "PGANUC", "ATHOIL",
      "PGOTHREN", "PGSOL", "PGAWND", "ATHLGN", "PGCSP", "PGSHYD", "PGAWNO"
    )
  )
  
  # aggregate from fuels to reporting fuel categories
  TProdElecfuel <- toolAggregate(TProdElecfuel, dim = 3, rel = mapProdElec, from = "ProdElec", to = "OPEN_PROM")
  
  getItems(TProdElecfuel,3) <- paste0("Secondary Energy|Electricity|", getItems(TProdElecfuel,3))
  
  TProdElec <- mbind(TProdElec, TProdElecfuel)
  
  TProdElec[is.na(TProdElec)] <- 0
  TProdElec <- as.quitte(TProdElec) %>%
    interpolate_missing_periods(period = min(getYears(TProdElec,as.integer=TRUE)):max(getYears(TProdElec,as.integer=TRUE)), expand.values = TRUE)
  TProdElec <- as.quitte(TProdElec) %>% as.magpie()
  years_in_horizon <-  horizon[horizon %in% getYears(TProdElec, as.integer = TRUE)]
  TProdElec <- TProdElec[intersect(getRegions(TProdElec),getISOlist()),,]
  TProdElec <- toolCountryFill(TProdElec, fill = 0)
  
  TProdElec_agg <- toolAggregate(TProdElec, rel = rmap)
  
  TProdElecGLO <- dimSums(TProdElec_agg, 1)
  getItems(TProdElecGLO, 1) <- "World"
  TProdElec_agg <- mbind(TProdElec_agg, TProdElecGLO)
  
  years_in_horizon <-  horizon[horizon %in% getYears(TProdElec_agg, as.integer = TRUE)]
  
  # write data in mif file
  write.report(TProdElec_agg[, years_in_horizon, ], file = "reporting.mif", model = "TProdElec", unit = "TWh", append = TRUE, scenario = "historical")
  
  ######### IRENA Capacity
  IRENA <- readSource("IRENA")
  IRENA <- toolCountryFill(IRENA, fill = NA)
  IRENA[is.na(IRENA)] <- 0
  IRENACapacity <- IRENA[,,"Electricity capacity on grid"]
  
  IRENAtoPGALL <- toolGetMapping(
    name = "IRENAtoPGALL.csv",
    type = "sectoral",
    where = "mrprom"
  ) %>%
    separate_rows(IRENA, sep = ",")
  
  map <- IRENAtoPGALL %>%
    mutate(IRENA = trimws(IRENA)) %>%
    filter(!is.na(IRENA), IRENA != "")
  
  IRENACapacity <- IRENACapacity[,,map[["IRENA"]]]
  IRENACapacity <- collapseDim(IRENACapacity, dim = c(3.2,3.3,3.4))
  IRENACapacity <- IRENACapacity / 1000 # convert from MW to GW
  
  rename_IRENA <- c(
    "Coal"                       = "Coal",
    "Natural gas"                = "Gas",
    "Bioenergy"                  = "Biofuels",
    "Non-renewable waste"        = "Biofuels",
    "Other non-renewable energy" = "Geothermal and other renewable sources",
    "Oil"                        = "Oil",
    "Renewable hydropower"       = "Hydro",
    "Onshore wind energy"        = "Wind",
    "Solar photovoltaic"         = "Solar",
    "Solar thermal energy"       = "Solar",
    "Marine energy"              = "Geothermal and other renewable sources",
    "Geothermal energy"          = "Geothermal and other renewable sources",
    "Nuclear energy"             = "Nuclear",
    "Offshore wind energy"       = "Wind"
  )
  
  df_rename_IRENA <- data.frame(
    IRENA = names(rename_IRENA),
    PGALL = as.vector(rename_IRENA),
    stringsAsFactors = FALSE
  )
  
  IRENACapacity <- toolAggregate(IRENACapacity, dim = 3, rel = df_rename_IRENA, from = "IRENA", to = "PGALL") 
  
  renewables <- c(
    "Solar",
    "Wind",
    "Hydro",
    "Biofuels",
    "Geothermal and other renewable sources"
  )
  
  IRENACapacityRenewables <- IRENACapacity[, , renewables]
  IRENACapacityRenewables <- dimSums(IRENACapacityRenewables, 3)
  getItems(IRENACapacityRenewables, 3) <- "Renewables"
  IRENACapacity <- mbind(IRENACapacity, IRENACapacityRenewables)
  
  getItems(IRENACapacity, 3) <- paste0("Capacity|Electricity","|", getItems(IRENACapacity, 3))
  
  years_in_horizon <-  horizon[horizon %in% getYears(IRENACapacity, as.integer = TRUE)]
  
  # aggregation
  IRENACapacity[is.na(IRENACapacity)] <- 0
  IRENACapacity <- toolAggregate(IRENACapacity, rel = rmap)
  
  IRENACapacity_GLO <- dimSums(IRENACapacity, 1)
  getItems(IRENACapacity_GLO, 1) <- "World"
  IRENACapacity <- mbind(IRENACapacity, IRENACapacity_GLO)
  
  IRENACapacity_total <- dimSums(IRENACapacity, 3)
  getItems(IRENACapacity_total, 3) <- "Capacity|Electricity"
  IRENACapacity <- mbind(IRENACapacity, IRENACapacity_total)
  
  # write data in mif file
  write.report(IRENACapacity[, years_in_horizon, ],file = "reporting.mif", model = "IRENACapacity", unit = "GW", append = TRUE, scenario = "historical")
  
  ######### IRENA SE
  IRENA <- readSource("IRENA")
  IRENA <- toolCountryFill(IRENA, fill = NA)
  IRENA[is.na(IRENA)] <- 0
  IRENAGeneration <- IRENA[,,"Electricity Generation"][,,"On-grid"]
  
  IRENAGeneration <- collapseDim(IRENAGeneration, dim = c(3.2,3.3,3.4))

  rename_IRENAGeneration <- c(
    "Solar photovoltaic"         = "Solar",
    "Onshore wind energy"        = "Wind",
    "Renewable hydropower"        = "Hydro",
    "Oil"                        = "Oil",
    "Fossil fuels n_e_s_"         = "Oil",
    "Solar thermal energy"        = "Solar",
    "Natural gas"                = "Gas",
    "Renewable municipal waste"   = "Biofuels",
    "Solid biofuels"              = "Biofuels",
    "Biogas"                     = "Biofuels",
    "Coal and peat"              = "Coal",
    "Nuclear"                    = "Nuclear",
    "Pumped storage"             = "storage",
    "Marine energy"              = "Geothermal and other renewable sources",
    "Geothermal energy"          = "Geothermal and other renewable sources",
    "Liquid biofuels"            = "Biofuels",
    "Other non-renewable energy"  = "Geothermal and other renewable sources",
    "Mixed Hydro Plants"         = "Hydro",
    "Offshore wind energy"       = "Wind"
  )
  
  df_rename_IRENAGeneration <- data.frame(
    IRENA = names(rename_IRENAGeneration),
    PGALL = as.vector(rename_IRENAGeneration),
    stringsAsFactors = FALSE
  )
  
  IRENAGeneration <- toolAggregate(IRENAGeneration[,,df_rename_IRENAGeneration[,"IRENA"]], dim = 3, rel = df_rename_IRENAGeneration, from = "IRENA", to = "PGALL") 
  
  IRENAGeneration <- IRENAGeneration / 1000
  
  renewables <- c(
    "Solar",
    "Wind",
    "Hydro",
    "Biofuels",
    "Geothermal and other renewable sources"
  )
  
  IRENAGenerationRenewables <- IRENAGeneration[, , renewables]
  IRENAGenerationRenewables <- dimSums(IRENAGenerationRenewables, 3)
  getItems(IRENAGenerationRenewables, 3) <- "Renewables"
  IRENAGeneration <- mbind(IRENAGeneration, IRENAGenerationRenewables)
  
  getItems(IRENAGeneration, 3) <- paste0("Secondary Energy|Electricity","|", getItems(IRENAGeneration, 3))
  
  years_in_horizon <-  horizon[horizon %in% getYears(IRENAGeneration, as.integer = TRUE)]
  
  # aggregation
  IRENAGeneration[is.na(IRENAGeneration)] <- 0
  IRENAGeneration <- toolAggregate(IRENAGeneration, rel = rmap)
  
  IRENAGeneration_GLO <- dimSums(IRENAGeneration, 1)
  getItems(IRENAGeneration_GLO, 1) <- "World"
  IRENAGeneration <- mbind(IRENAGeneration, IRENAGeneration_GLO)
  
  IRENAGeneration_total <- dimSums(IRENAGeneration, 3)
  getItems(IRENAGeneration_total, 3) <- "Secondary Energy|Electricity"
  IRENAGeneration <- mbind(IRENAGeneration, IRENAGeneration_total)
  
  # write data in mif file
  write.report(IRENAGeneration[, years_in_horizon, ],file = "reporting.mif", model = "IRENAGeneration", unit = "TWh", append = TRUE, scenario = "historical")
  
  ################
  
  #############
  # rename mif file
  fullVALIDATION_ADB <- read.report("reporting.mif")
  
  write.report(fullVALIDATION_ADB, file = paste0("fullVALIDATION_ADB.mif"))
  file.remove("reporting.mif")
  
  return(list(x = NULL,
              weight = NULL,
              unit = NULL,
              description = "VALIDATION_ADB"))
  
}

# Helpers---------------------------------------------------
getSharesTech <- function(take_shares, techProd_data, vars) {
  shares <- take_shares %>%
    as.quitte() %>%
    select(c("region", "variable", "period", "value")) %>%
    filter(variable %in% vars) %>%
    group_by(region, period) %>% # Group by region and period
    mutate(total_value = sum(value), share = value / total_value) %>%
    select(c("region", "variable", "period", "share")) %>%
    replace_na(list(share = 0)) %>%
    right_join(techProd_data, by = c("region", "period", "variable")) %>%
    mutate(value = value * share) %>%
    select(-share) %>%
    ungroup()
  return(shares)
}

getEmberCap <- function() {
  capacities <- readSource("EMBER", convert = TRUE)
  capacities <- capacities[, , "Capacity"]
  capacities <- collapseDim(capacities, 3.3)
  
  mapEMBER <- data.frame(
    EMBER = c(
      "Bioenergy", "Coal", "Gas", "Hydro", "Nuclear", "Other Fossil",
      "Other Renewables", "Solar", "Wind"
    ),
    OPEN_PROM = c(
      "ATHBMSWAS", "ATHCOAL", "ATHGAS", "PGLHYD", "PGANUC", "ATHOIL",
      "PGOTHREN", "PGSOL", "PGAWND"
    )
  )
  
  # aggregate from ENERDATA fuels to reporting fuel categories
  capacities <- toolAggregate(capacities, dim = 3.1, rel = mapEMBER, from = "EMBER", to = "OPEN_PROM")
  
  techProd <- as.quitte(capacities) %>% as.magpie()
  
  # Set NA to 0
  techProd[is.na(techProd)] <- 0
  return(techProd)
}


getEmberProdElec <- function() {
  power <- readSource("EMBER", convert = TRUE)
  power <- power[, , "Electricity generation"]
  power <- collapseDim(power, 3.3)
  
  mapEMBER <- data.frame(
    EMBER = c(
      "Bioenergy", "Coal", "Gas", "Hydro", "Nuclear", "Other Fossil",
      "Other Renewables", "Solar", "Wind"
    ),
    OPEN_PROM = c(
      "ATHBMSWAS", "ATHCOAL", "ATHGAS", "PGLHYD", "PGANUC", "ATHOIL",
      "PGOTHREN", "PGSOL", "PGAWND"
    )
  )
  
  # aggregate from ENERDATA fuels to reporting fuel categories
  power <- toolAggregate(power, dim = 3.1, rel = mapEMBER, from = "EMBER", to = "OPEN_PROM")
  
  techProd <- as.quitte(power) %>% as.magpie()
  
  # Set NA to 0
  techProd[is.na(techProd)] <- 0
  return(techProd)
}