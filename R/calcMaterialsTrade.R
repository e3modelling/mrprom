#' calcMaterialsTrade from UN Comtrade.
#'
#' @return The read-in data into a magpie object.
#'
#' @author Anastasis Giannousakis, Fotis Sioutas, Giannis Tolios
#'
#' @examples
#' \dontrun{
#' a <- calcOutput(type = "MaterialsTrade", aggregate = TRUE)
#' }
#' @importFrom quitte as.quitte interpolate_missing_periods
#' @importFrom dplyr filter select

calcMaterialsTrade <- function() {
  
  fStartHorizon <- toolReadEvalGlobal(
    system.file(file.path("extdata", "main.gms"), package = "mrprom")
  )["fStartHorizon"]
  fEndY  <- toolReadEvalGlobal(
    system.file(file.path("extdata", "main.gms"), package = "mrprom")
  )["fEndY"]
  
  x <- readSource("UNComtradeMaterialsTrade", convert = TRUE)
  
  x <- x[,fStartHorizon:fEndY,]
  
  qx <- as.quitte(x) %>%
    interpolate_missing_periods(period =  fStartHorizon:fEndY, expand.values = FALSE)
  
  x <- as.magpie(qx)
  
  x[is.na(x)] <- 0
  
  # Pig iron
  pig_iron <- x[, , "7201"]
  pig_iron <- dimSums(pig_iron, 3.3)
  pig_iron <- add_dimension(pig_iron, dim = 3.3, add = "type")
  getItems(pig_iron, 3.3) <- "PIGIRON"
  
  # Direct Reduced Iron (DRI)
  DRI <- x[, , "7203"]
  DRI <- dimSums(DRI, 3.3)
  DRI <- add_dimension(DRI, dim = 3.3, add = "type")
  getItems(DRI, 3.3) <- "DRI"
  
  # Scrap input
  scrap_input <- x[, , "7204"]
  scrap_input <- dimSums(scrap_input, 3.3)
  scrap_input <- add_dimension(scrap_input, dim = 3.3, add = "type")
  getItems(scrap_input, 3.3) <- "SCRAP"
  
  # Final products (before rolling)
  # final_products_before_rolling <- x[, , c(
  #   "7218", "7224"
  # )]
  
  # Final products (after rolling)
  final_products_after_rolling <- x[, , c(
    as.character(7208:7217),
    as.character(7219:7223),
    as.character(7225:7229)
  )]
  final_products_after_rolling <- dimSums(final_products_after_rolling, 3.3)
  final_products_after_rolling <- add_dimension(final_products_after_rolling, dim = 3.3, add = "type")
  getItems(final_products_after_rolling, 3.3) <- "STEEL"
  
  xfinal <- mbind(pig_iron, DRI, scrap_input, final_products_after_rolling)
  
  xfinal <- xfinal / 1e9
  
  getItems(xfinal, 3.2) <- "Mt" #kg tomegatonnes
    
  list(x = xfinal,
       weight = NULL,
       unit = "Mt",
       description = "MaterialsTrade from UN Comtrade data")
}
