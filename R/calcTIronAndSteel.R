#' calcTIronAndSteel
#' 
#' @return magpie object
#'
#' @author Michael Madianos, Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- calcOutput(type = "TIronAndSteel", aggregate = FALSE)
#' }
#'
#' @importFrom quitte as.quitte interpolate_missing_periods
#' @importFrom dplyr %>% filter mutate select left_join arrange group_by distinct ungroup group_modify rename case_when lag if_else
#' @importFrom tidyr pivot_wider

calcTIronAndSteel <- function() {
  
  fStartY <- toolReadEvalGlobal(system.file(file.path("extdata", "main.gms"), package = "mrprom"))["fStartY"]
  fEndHorizon <- toolReadEvalGlobal(system.file(file.path("extdata", "main.gms"), package = "mrprom"))["fEndHorizon"]
  
  PRIMES_IS <- getPrimesIronAndSteel()
  IEA_IS <- getIEAIronAndSteel()
  
  TIronAndSteel_growth_rates <- mbind(PRIMES_IS, IEA_IS)
  
  TIronAndSteel_growth_rates <- TIronAndSteel_growth_rates[,fStartY : fEndHorizon,]
  
  w <- calcOutput(type = "IFuelCons2", aggregate = FALSE)
  w <- w[,,"IS"]
  w <- w[,2023,]
  w <- dimSums(w, 3)
  
  list(
    x = TIronAndSteel_growth_rates,
    weight = w,
    unit = "growth rates",
    description = "PRIMES,IEA;"
  )
}

# Helpers---------------------------------------------------
getPrimesIronAndSteel <- function() {
  # Primes data
  PrimesIronAndSteel <- readSource("PrimesIronAndSteel")
  
  PrimesIronAndSteel <- PrimesIronAndSteel[getRegions(PrimesIronAndSteel)[getRegions(PrimesIronAndSteel) %in% as.character(getISOlist())], , ]
  
  fStartHorizon <- toolReadEvalGlobal(system.file(file.path("extdata", "main.gms"), package = "mrprom"))["fStartHorizon"]
  
  PrimesIronAndSteel <- as.quitte(PrimesIronAndSteel) %>%
    interpolate_missing_periods(period = seq(2000, 2100, 1), expand.values = TRUE) %>%
    as.magpie()
  
  a <- PrimesIronAndSteel[, fStartHorizon:2100, ]
  a <- a / 1000
  a <- collapseDim(a,3.1)
  getItems(a, 3.1) <- "Iron and steel"
  getItems(a, 3.2) <- "Million tonnes"
  
  # ###Multiply Primes after 2070 with trends from IEA
  # IEA_WEO_2025 <- readSource("IEA_WEO_2025_ExtendedData", subtype = "IEA_WEO_2025_ExtendedData",convert = FALSE)
  # max_IEA_years <- max(getYears(IEA_WEO_2025, as.integer = TRUE))
  # IEA_WEO_2025 <- IEA_WEO_2025[,,"Iron and steel"][,,"Current Policies Scenario"][,,"Million tonnes"]
  # IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.1)
  # IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.1)
  # IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.4)
  # IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.3)
  # 
  # IEA_WEO_2025 <- IEA_WEO_2025["European Union",,]
  # 
  # IEA_WEO_2025 <- as.quitte(IEA_WEO_2025)
  # 
  # IEA_WEO_2025[["region"]] <- toolCountry2isocode((IEA_WEO_2025[["region"]]), mapping =
  #                                                   c("European Union" = "DEU"))
  # 
  # IEA_WEO_2025 <- as.quitte(IEA_WEO_2025)
  # IEA_WEO_2025 <- as.magpie(IEA_WEO_2025)
  # 
  # IEA_WEO_2025 <- toolCountryFill(IEA_WEO_2025, fill = NA)
  # IEA_WEO_2025[setdiff(getISOlist(),"DEU"),,] <- IEA_WEO_2025["DEU",,]
  # 
  # IEA_WEO_2025 <-   as.quitte(IEA_WEO_2025) %>%
  #   interpolate_missing_periods(period = seq(2010, 2100, 1), expand.values = TRUE) %>%
  #   select(c("region", "period", "value"))
  # 
  # IEA <- as.quitte(IEA_WEO_2025) %>%
  #   arrange(region, period) %>%   # Sort by region, product, and period
  #   group_by(region) %>%          # Group by region and product
  #   mutate(
  #     prev_value = lag(value),
  #     diff_ratio = (value - prev_value) / if_else(prev_value == 0, 1, prev_value)
  #   ) %>%
  #   ungroup()
  # 
  # IEA <- select(IEA,"region","unit","period","diff_ratio")
  # 
  # names(IEA) <- sub("diff_ratio", "value", names(IEA))
  # 
  # #set trend equal to 2050 after this year
  # IEA <- IEA %>%
  #   group_by(region) %>%
  #   mutate(
  #     value_2050 = value[period == 2050][1],  # grab value for 2050 within each region-product group
  #     value = ifelse(period > 2050, value_2050, value)
  #   ) %>%
  #   select(-value_2050) %>%
  #   ungroup()
  # 
  # IEA <- as.quitte(IEA) %>% as.magpie()
  # 
  # #2010 is NA and set equal to 2011
  # IEA[,2010,] <- IEA[,2011,]
  # 
  # IEA <- as.quitte(IEA) %>%
  #   interpolate_missing_periods(period = seq(2010, 2021, 1), expand.values = TRUE) %>%
  #   select(c("region", "period", "variable", "value"))
  # 
  # historical <- a
  # historical <- collapseDim(historical,3.2)
  # 
  # IEA <- filter(IEA,region %in% getItems(historical,1))
  # 
  # IEA <- as.quitte(IEA)
  # qa <- as.quitte(historical)
  # IEA[["variable"]] <- qa[["variable"]]
  # 
  # df <- qa %>%
  #   left_join(IEA, by = c("model","scenario","region","variable","unit","period"))
  # 
  # names(df) <- sub("value.x", "value", names(df))
  # names(df) <- sub("value.y", "multiplier", names(df))
  # 
  # df <- filter(df, period > 2069)
  # 
  # # If a value.y is missing for a given period,
  # # it looks at the previous period’s value.y and adjusts
  # # it by the same growth rate that happened in value.x
  # 
  # df_updated <- df %>%
  #   group_by(region, variable) %>%
  #   arrange(period) %>%
  #   group_modify(~ {
  #     d <- .x
  #     start <- which(!is.na(d$value))[1]
  #     if (!is.na(start)) {
  #       for (i in (start + 1):nrow(d)) {
  #         d$value[i] <- d$value[i - 1] + d$value[i - 1] * d$multiplier[i - 1]
  #       }
  #     }
  #     d
  #   }) %>%
  #   ungroup()
  # 
  # df_updated <- select(df_updated, "region","model","scenario","period","value","variable")
  # 
  # a <- as.quitte(filter(df_updated,period>2019)) %>% as.magpie()
  # 
  # a <- add_dimension(a, dim = 3.2, add = "unit", nm = "Mtn")
  # historical <- add_dimension(historical, dim = 3.2, add = "unit", nm = "Mtn")
  # 
  # a <- mbind(historical[,setdiff(getYears(historical),getYears(a)),], a)
  
  qa_growth <- as.quitte(a) %>%
    arrange(region, variable, unit, period) %>%
    group_by(region, variable, unit) %>%
    mutate(
      growth_rate = case_when(
        value == 0 & lag(value) == 0 ~ 0,
        value <= 0 | lag(value) <= 0 ~ NA_real_,
        TRUE ~ value / lag(value) - 1
      )
    ) %>%
    ungroup() %>%
    select(-value) %>%
    rename(value = growth_rate)
  
  a <- as.quitte(qa_growth) %>% as.magpie()
  
  a["MLT",2016,] <- 0
  
  a[,2010,] <- a[,2011,]
  
  a <- a[,2010:2070,]
  
  a <- add_columns(a, addnm = "y2100", dim = 2, fill = 0)
  
  a <-   as.quitte(a) %>%
    interpolate_missing_periods(period = seq(2010, 2100, 1), expand.values = TRUE)
  
  a <- as.quitte(a) %>% as.magpie()
  
  # set NA to 0
  a[is.na(a)] <- 0
  
  getItems(a, 3.2) <- "growth rate"
  
  return(a)
}

getIEAIronAndSteel <- function() {
  
  ###Multiply Primes after 2070 with trends from IEA
  IEA_WEO_2025 <- readSource("IEA_WEO_2025_ExtendedData", subtype = "IEA_WEO_2025_ExtendedData", convert = FALSE)
  max_IEA_years <- max(getYears(IEA_WEO_2025, as.integer = TRUE))
  IEA_Historical <- IEA_WEO_2025[,,"Iron and steel"][,,"Historical"][,,"Million tonnes"]
  IEA_Historical <- collapseDim(IEA_Historical,3.1)
  IEA_Historical <- collapseDim(IEA_Historical,3.1)
  IEA_Historical <- collapseDim(IEA_Historical,3.4)
  
  IEA_WEO_2025 <- IEA_WEO_2025[,,"Iron and steel"][,,"Current Policies Scenario"][,,"Million tonnes"]
  IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.1)
  IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.1)
  IEA_WEO_2025 <- collapseDim(IEA_WEO_2025,3.4)
  
  IEA_WEO_2025 <- mbind(IEA_Historical[,c(2010,2015,2023,2024),], IEA_WEO_2025[,c(2035,2040,2045,2050),])
  
  # filter years
  fStartHorizon <- toolReadEvalGlobal(system.file(file.path("extdata", "main.gms"), package = "mrprom"))["fStartHorizon"]
  
  IEA_WEO_2025 <- as.quitte(IEA_WEO_2025)
  
  IEA_WEO_2025[["region"]] <- toolCountry2isocode((IEA_WEO_2025[["region"]]), mapping =
                                                    c("Africa" = "SSA",
                                                      "Middle East" = "MEA",
                                                      "Eurasia" = "REF",
                                                      "Southeast Asia" = "OAS",
                                                      "Central and South America" = "LAM",
                                                      "Asia Pacific" = "CAZ",
                                                      "Europe" = "NEU",
                                                      "European Union" = "ELL"))
  
  IEA_WEO_2025 <- filter(IEA_WEO_2025, !is.na(IEA_WEO_2025[["region"]]))
  IEA_WEO_2025 <- filter(IEA_WEO_2025, !is.na(IEA_WEO_2025[["value"]]))
  IEA_WEO_2025 <- distinct(IEA_WEO_2025)
  IEA_WEO_2025 <- as.quitte(IEA_WEO_2025) %>% 
    interpolate_missing_periods(period = fStartHorizon : 2100, expand.values = TRUE)
  
  IEA_WEO_2025 <- as.quitte(IEA_WEO_2025) %>% as.magpie()
  
  #calculate CAZ,NEU and ELL value
  IEA_WEO_2025["CAZ",,] <- IEA_WEO_2025["CAZ",,] - IEA_WEO_2025["OAS",,]
  
  #ELL and NEU have the same trends
  IEA_non_EU <- IEA_WEO_2025["NEU",,] - IEA_WEO_2025["ELL",,]
  IEA_WEO_2025["NEU",,] <- IEA_non_EU
  
  map <- toolGetMapping("regionmappingOPDEV5.csv", "regional", where = "mrprom")
  
  map_IEA <- filter(map, Region.Code %in% getRegions(IEA_WEO_2025))
  
  #set SE of countries equal to their regions
  IEA <-  toolAggregate(IEA_WEO_2025[unique(map_IEA[,"Region.Code"]),,], rel = map_IEA,  from = "Region.Code", to = "ISO3.Code", weight = NULL)
  
  #calculate region CHA
  IEA_CHA <- IEA_WEO_2025["CHN",,]
  
  IEA_CHA <- add_columns(IEA_CHA, addnm = "HKG", dim = 1, fill = NA)
  IEA_CHA <- add_columns(IEA_CHA, addnm = "MAC", dim = 1, fill = NA)
  IEA_CHA <- add_columns(IEA_CHA, addnm = "TWN", dim = 1, fill = NA)
  
  IEA_CHA["HKG",,] <- IEA_CHA["CHN",,]
  IEA_CHA["MAC",,] <- IEA_CHA["CHN",,]
  IEA_CHA["TWN",,] <- IEA_CHA["CHN",,]
  
  IEA <- mbind(IEA, IEA_CHA)
  
  qa_growth <- as.quitte(IEA) %>%
    arrange(region, variable, unit, period) %>%
    group_by(region, variable, unit) %>%
    mutate(
      growth_rate = case_when(
        value == 0 & lag(value) == 0 ~ 0,
        value <= 0 | lag(value) <= 0 ~ NA_real_,
        TRUE ~ value / lag(value) - 1
      )
    ) %>%
    ungroup() %>%
    select(-value) %>%
    rename(value = growth_rate)
  
  qa_growth <-   as.quitte(qa_growth) %>%
    interpolate_missing_periods(period = seq(2010, 2100, 1), expand.values = TRUE)
  
  a <- as.quitte(qa_growth) %>% as.magpie()
  
  a[,2010,] <- a[,2011,]
  
  a <- a[,2010:2050,]
  
  a <- add_columns(a, addnm = "y2100", dim = 2, fill = 0)
  
  a <-   as.quitte(a) %>%
    interpolate_missing_periods(period = seq(2010, 2100, 1), expand.values = TRUE)
  
  a <- as.quitte(a) %>% as.magpie()
  
  # set NA to 0
  a[is.na(a)] <- 0
  
  a <- collapseDim(a, 3.3)
  getItems(a, 3.2) <- "growth rate"
  
  return(a)
}
