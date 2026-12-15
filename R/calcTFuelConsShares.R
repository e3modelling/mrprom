#' calcTFuelConsShares
#' 
#' Fuel consumption share projections
#' Aggregates projected shares of fuel consumption by fuel type from multiple
#' sectoral projection sources (domestic, PCH, NEN and industrial sectors) to the
#' country (ISO3) level. Aggregation is performed using fuel-consumption-based
#' weights derived from historical fuel consumption data.
#' 
#' @return OPENPROM input data iFuelConsXXX
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- calcOutput(type = "TFuelConsShares")
#' }
#'
#' @importFrom dplyr filter %>% mutate select last rename
#' @importFrom tidyr pivot_wider separate_rows crossing
#' @importFrom quitte as.quitte
#' @importFrom magclass as.magpie
#' @importFrom eurostat get_eurostat


calcTFuelConsShares <- function(subtype = "TRANSE") {
  
  # compute weights for aggregation by population
  map <- toolGetMapping("regionmappingOPDEV5.csv", "regional", where = "mrprom")
  
  fStartHorizon <- toolReadEvalGlobal(
    system.file(file.path("extdata", "main.gms"), package = "mrprom")
  )["fStartHorizon"]
  
  # EFS -> EF mapping
  EFtoEFS <- toolGetMapping(
    name = "EFtoEFS.csv",
    type = "blabla_export",
    where = "mrprom"
  ) %>%
    separate_rows("EFS", sep = ",") %>%
    mutate(EFS = trimws(EFS), EF = trimws(EF)) %>%
    rename(ef = "EF", efs = "EFS") %>%
    as.data.frame()
  
  # extended mapping: EF -> EF (for items already at EF level) and BMSWAS halves
  EFlist <- unique(EFtoEFS$ef)
  relEF <- unique(rbind(EFtoEFS,
                        data.frame(ef = EFlist, efs = EFlist),
                        data.frame(ef = c("WOODFUEL", "WASTE"), efs = c("WOODFUEL2", "WASTE2"))))
  
  DOMSE <- readSource("TDOMSEshareproj", subtype = "Shares")
  DOMSE[is.na(DOMSE)] <- 0
  
  INDSEa <- readSource("TSharesINDSE", subtype = "PrimesShares")
  INDSEb <- readSource("TSharesINDSE", subtype = "IEAShares")
  getItems(INDSEb, 3.2)[getItems(INDSEb, 3.2) %in% c("GDO","GSL","KRS")] <- c("FGDO", "FGSL", "FKRS")
  
  # INDSEa: split BMSWAS, aggregate to EF
  INDSEa[is.na(INDSEa)] <- 0
  WOODFUEL <- INDSEa[, , "BMSWAS"] / 2
  getItems(WOODFUEL, 3.2) <- "WOODFUEL2"
  WASTE <- INDSEa[, , "BMSWAS"] / 2
  getItems(WASTE, 3.2) <- "WASTE2"
  INDSEa <- mbind(INDSEa[, , setdiff(getItems(INDSEa, 3.2), "BMSWAS")], WOODFUEL, WASTE)
  INDSEa <- toolAggregate(INDSEa, rel = relEF, from = "efs", to = "ef", dim = 3.2, partrel = TRUE)
  
  # INDSEb: split BMSWAS, aggregate to EF
  INDSEb[is.na(INDSEb)] <- 0
  WOODFUEL <- INDSEb[, , "BMSWAS"] / 2
  getItems(WOODFUEL, 3.2) <- "WOODFUEL2"
  WASTE <- INDSEb[, , "BMSWAS"] / 2
  getItems(WASTE, 3.2) <- "WASTE2"
  INDSEb <- mbind(INDSEb[, , setdiff(getItems(INDSEb, 3.2), "BMSWAS")], WOODFUEL, WASTE)
  INDSEb <- toolAggregate(INDSEb, rel = relEF, from = "efs", to = "ef", dim = 3.2, partrel = TRUE)
  
  INDSEa <- add_columns(INDSEa, addnm = setdiff(EFlist, getItems(INDSEa,3.2)), dim = 3.2, fill = 0)
  INDSEb <- add_columns(INDSEb, addnm = setdiff(EFlist, getItems(INDSEb,3.2)), dim = 3.2, fill = 0)
  INDSEb <- INDSEb[, , getItems(INDSEa, 3)]
  
  INDSE <- mbind(INDSEa, INDSEb)
  
  x <- mbind(DOMSE, INDSE)
  
  w <- calcOutput(type = "IFuelCons2", aggregate = FALSE)
  w[is.na(w)] <- 0
  # aggregate weights from EFS to EF
  w <- toolAggregate(w, rel = relEF, from = "efs", to = "ef", dim = 3.2, partrel = TRUE)
  w <- add_columns(w, addnm = setdiff(getItems(x,3),getItems(w,3)), dim = 3, fill = 0)
  w <- w[,2023,]
  w <- collapseDim(w, 2)
  w <- w[,, getItems(x, 3)]
  w[w==0] <- 1e-6
  
  x <- toolAggregate(x, rel = map, weight = NULL, from = "Region.Code", to = "ISO3.Code", dim = 1)
  
  list(x = x,
       weight = w,
       unit = "shares",
       description = "fuel consumption targets shares")
  
}