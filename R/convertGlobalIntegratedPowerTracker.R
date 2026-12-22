#' convertGlobalIntegratedPowerTracker
#'
#' The ISO codes of "GlobalIntegratedPowerTracker" data are compared with the official ISO code country list.
#'
#' @param x MAgPIE object.
#'
#' @return The "GlobalIntegratedPowerTracker" data with spatial entries for each country.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("GlobalIntegratedPowerTracker", convert = TRUE)
#' }
#'

convertGlobalIntegratedPowerTracker <- function(x) {
  
  suppressMessages(
    suppressWarnings(
      x <- toolCountryFill(x, fill = NA)
    )
  )
  return(x[as.character(getISOlist()), , ])
  
}
