#' readGlobalIntegratedPowerTracker
#' 
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("GlobalIntegratedPowerTracker")
#' }
#'
#' @importFrom dplyr %>% filter select rename group_by summarise mutate
#' @importFrom tidyr replace_na
#' @importFrom quitte as.quitte
#' @importFrom readxl read_excel
#'
readGlobalIntegratedPowerTracker <- function() {
  
  x <- read_excel(
    "Global Integrated Power September 2026 V2.xlsx",
    sheet = "Power facilities",
    col_names = TRUE,
    guess_max = 200000
  )
  
  # x <- x[,c(2,9:13)]
  x <- x %>%
    select(
      `Country/area`,
      `Capacity (MW)`,
      `Status`,
      `Start year`,
      `Retired year`,
      `Technology`,
      `Fuel (combustion only)`,
      `Fuel classification (oil/gas only)`,
      `CCS`
    )
  
  operating <- filter(x, Status == "operating") %>% select(- `Status`)
  
  operating <- operating %>%
    rename(
      region   = `Country/area`,
      value    = `Capacity (MW)`,
      variable = Technology,
      period   = `Start year`
    ) %>% select(- `Retired year`)
  
  # Retired <- operating %>%
  #   rename(
  #     region   = `Country/area`,
  #     value    = `Capacity (MW)`,
  #     variable = Technology,
  #     period   = `Retired year`
  #   ) %>% select(- `Start year`)
  
  Start <- operating %>%
    group_by(region, period, variable, CCS, `Fuel classification (oil/gas only)`,
             `Fuel (combustion only)`) %>%
    summarise(
      value = sum(value, na.rm = TRUE),
      .groups = "drop"
    )
  
  x <- Start
  
  suppressWarnings({
    x[["region"]] <- toolCountry2isocode(x[["region"]],mapping = c("Bonaire, Sint Eustatius, and Saba" = "BES",
                                                                   "Saint Helena, Ascension, and Tristan da Cunha" = "SHN",
                                                                   "Virgin Islands (U.S.)" = "VIR"))
  })
  
  x <- as.quitte(x)
  
  x <- x %>%
    mutate(
      variable = replace_na(as.character(variable), "unknown"),
      period = replace_na(as.character(period), "unknown")
    )
  
  x <- x %>%
    filter(
      period != "unknown",
      !variable %in% c("unknown", "Unknown", "unknown type")
    )
  
  x[["unit"]] <- "MW"
  x <- as.quitte(x)
  x <- as.magpie(x)
  x[is.na(x)] <- 0

  
  list(x = x,
       weight = NULL,
       description = c(category = "Capacity electricity",
                       type = "Global Integrated Power",
                       filename = "Global Integrated Power September 2026 V2.xlsx",
                       `Indicative size (MB)` = 0.33,
                       dimensions = "3D",
                       unit = "MW",
                       Confidential = "project"))
}
