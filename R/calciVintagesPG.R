#' calcVintagesPG
#'
#' @return  Magpie object with the VintagesPG for electricity per year
#'
#' @author Fotis Sioutas
#' @examples
#' \dontrun{
#' a <- calcOutput(type = "iVintagesPG", aggregate = FALSE)
#' }
#'
#' @importFrom dplyr %>% mutate case_when count filter select
#' @importFrom stringr str_detect
#' @importFrom quitte as.quitte


calciVintagesPG <- function() {
  
  x <- readSource("GlobalIntegratedPowerTracker")
  
  x[is.na(x)] <- 0
  
  # Get all full variable names from dimension 3
  variables <- getItems(x, dim = 3)
  
  # Create mapping
  technology_mapping <- data.frame(
    original = variables,
    Code = NA_character_,
    stringsAsFactors = FALSE
  )
  
  # Extract technology from each variable
  technology_mapping$technology <- sub("\\.MW\\..*$", "", variables)
  
  # STEP 1: Main technology mapping
  technology_mapping <- technology_mapping %>%
    mutate(
      Code = case_when(
        
        # SOLAR
        technology %in% c("PV", "Assumed PV") ~ "PGSOL",
        technology == "Solar Thermal" ~ "PGCSP",
        
        # WIND
        technology == "Onshore" ~ "PGAWND",
        str_detect(technology, "^Offshore") ~ "PGAWNO",
        
        # HYDRO (size not distinguished)
        technology %in% c(
          "conventional storage",
          "run-of-river",
          "pumped storage",
          "conventional and pumped storage",
          "conventional and run-of-river"
        ) ~ "PGLHYD",
        
        # GEOTHERMAL
        technology %in% c(
          "binary cycle",
          "flash steam - single",
          "flash steam - double",
          "flash steam - triple",
          "flash steam - unknown",
          "dry steam",
          "enhanced geothermal systems (EGS)"
        ) ~ "PGOTHREN",
        
        # NUCLEAR
        str_detect(technology, "reactor") ~ "PGANUC",
        
        # COAL WITH CCS
        str_detect(original, "coal: lignite with CCS") ~ "ATHLGNCCS",
        
        str_detect(
          original,
          "coal: (bituminous|subbituminous|anthracite|waste coal) with CCS"
        ) ~ "ATHCOALCCS",
        
        # GAS WITH CCS
        str_detect(original, "\\.yes\\.") &
          str_detect(original, "fossil gas:") &
          !str_detect(original, "Multi Fuel") ~ "ATHGASCCS",
        
        # LIGNITE
        str_detect(original, "coal: lignite") ~ "ATHLGN",
        
        # HARD COAL
        str_detect(
          original,
          "coal: (bituminous|subbituminous|anthracite|waste coal)"
        ) ~ "ATHCOAL",
        
        # NATURAL GAS
        str_detect(original, "\\.(Gas|LNG only)\\.") &
          str_detect(original, "fossil gas:") ~ "ATHGAS",
        
        # OIL
        str_detect(original, "\\.Oil\\.") &
          str_detect(original, "fossil liquids:") ~ "ATHOIL",
        
        # BIOMASS
        str_detect(original, "bioenergy:") &
          !str_detect(original, "fossil gas:|fossil liquids:|coal:") ~
          "ATHBMSWAS",
        
        TRUE ~ NA_character_
      )
    )
  
  # STEP 2: Map remaining multi-fuel combinations
  technology_mapping <- technology_mapping %>%
    mutate(
      Code = case_when(
        
        # Preserve existing mappings
        !is.na(Code) ~ Code,
        
        # LIGNITE WITH CCS
        str_detect(original, "coal: lignite with CCS") ~ "ATHLGNCCS",
        
        # HARD COAL WITH CCS
        str_detect(
          original,
          "coal: (bituminous|subbituminous|anthracite|waste coal) with CCS"
        ) ~ "ATHCOALCCS",
        
        # GAS WITH CCS
        str_detect(original, "\\.yes\\.") &
          str_detect(original, "fossil gas:") ~ "ATHGASCCS",
        
        # LIGNITE
        str_detect(original, "coal: lignite") ~ "ATHLGN",
        
        # HARD COAL
        str_detect(
          original,
          "coal: (bituminous|subbituminous|anthracite|waste coal)"
        ) ~ "ATHCOAL",
        
        # NATURAL GAS
        str_detect(
          original,
          "fossil gas: (natural gas|LNG|coalbed methane)"
        ) ~ "ATHGAS",
        
        # OIL
        str_detect(original, "fossil liquids:") ~ "ATHOIL",
        
        # BIOMASS
        str_detect(original, "bioenergy:") ~ "ATHBMSWAS",
        
        TRUE ~ NA_character_
      )
    )
  
  # STEP 3: Map remaining unknown coal and industrial gases
  technology_mapping <- technology_mapping %>%
    mutate(
      Code = case_when(
        
        # Preserve existing mappings
        !is.na(Code) ~ Code,
        
        # UNKNOWN COAL WITH CCS
        str_detect(original, "coal: unknown with CCS") ~ "ATHCOALCCS",
        
        # UNKNOWN COAL
        str_detect(original, "coal: unknown") ~ "ATHCOAL",
        
        # INDUSTRIAL BY-PRODUCT GASES
        str_detect(
          original,
          "industrial by-product: blast furnace gas|industrial by-product: coke oven gas"
        ) ~ "ATHGAS",
        
        # OTHER INDUSTRIAL BY-PRODUCT
        str_detect(original, "other: industrial by-product") ~ "ATHGAS",
        
        # UNKNOWN FOSSIL GAS
        str_detect(original, "fossil gas: unknown") ~ "ATHGAS",
        
        TRUE ~ NA_character_
      )
    )
  
  # STEP 4: Check mapping completeness
  
  # Total original combinations
  nrow(technology_mapping)
  
  # Count mapped combinations by technology
  technology_mapping %>%
    count(Code, sort = TRUE)
  
  # Count unmapped combinations
  sum(is.na(technology_mapping$Code))
  
  # Display all remaining unmapped combinations
  technology_mapping %>%
    filter(is.na(Code)) %>%
    select(original, technology)
  
  # Verify all original combinations are included
  stopifnot(
    nrow(technology_mapping) == length(variables),
    !anyDuplicated(technology_mapping$original)
  )
  
  technology_mapping <- technology_mapping %>%
    mutate(
      Code = case_when(
        !is.na(Code) ~ Code,
        
        str_detect(original, "\\.Gas\\.other: other$") ~ "ATHGAS",
        
        TRUE ~ NA_character_
      )
    )
  
  output <- toolAggregate(x, dim = 3, rel = technology_mapping, from = "original", to= "Code")
  
  output <- output[, as.numeric(sub("^y", "", getItems(output, 2))) >= 2010, ]
  output <- add_dimension(output, dim = 3.2, add = "unit", nm = "MW")
  
  list(
    x = output,
    weight = NULL,
    unit = "MW",
    description = "iVintagesPG"
  )
}
