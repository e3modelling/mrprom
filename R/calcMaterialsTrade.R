#' calcMaterialsTrade from UN Comtrade.
#'
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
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
  getItems(DRI, 3.3) <- "SPNGIRN"
  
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
  
  ProductionIS <- calcOutput(type = "iProductionIS", aggregate = FALSE)
  ProductionIS <- dimSums(ProductionIS, 3.2, na.rm = TRUE)
  ProductionIS <- dimSums(ProductionIS, 3.1, na.rm = TRUE)
  sharePRIM_STEEL <-  ProductionIS[,,c("PRIM_STEEL")] / dimSums(ProductionIS[,,c("PRIM_STEEL", "SEC_STEEL" )], 3, na.rm = TRUE)
  shareSEC_STEEL <-  ProductionIS[,,c("SEC_STEEL")] / dimSums(ProductionIS[,,c("PRIM_STEEL", "SEC_STEEL" )], 3, na.rm = TRUE)
  sharePRIM_STEEL <- sharePRIM_STEEL[,2023,]
  shareSEC_STEEL <- shareSEC_STEEL[,2023,]
  sharePRIM_STEEL <- collapseDim(sharePRIM_STEEL, c(2,3))
  shareSEC_STEEL <- collapseDim(shareSEC_STEEL, c(2,3))

  # ----------- Data handling -----
  sharePRIM_STEEL["MYS", , ] <- 0
  shareSEC_STEEL["MYS", , ] <- 1
  # ----------------------
  
  PRIM_STEEL <- final_products_after_rolling * sharePRIM_STEEL
  getItems(PRIM_STEEL, 3.3) <- "PRIM_STEEL"
  SEC_STEEL <- final_products_after_rolling * shareSEC_STEEL
  getItems(SEC_STEEL, 3.3) <- "SEC_STEEL"
  
  
  xfinal <- mbind(pig_iron, DRI, scrap_input, PRIM_STEEL, SEC_STEEL)
  
  xfinal <- xfinal / 1e9
  
  getItems(xfinal, 3.2) <- "Mt" #kg to megatonnes
  
  list(x = xfinal,
       weight = NULL,
       unit = "Mt",
       description = "Materials Trade from UN Comtrade data")
}
