#' convertUNComtrade
#'
#' @param x MAgPIE object.
#'
#' @return The "UN Comtrade" data with spatial entries for each country.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("UNComtradeMaterialsTrade", convert = TRUE)
#' }
#'

convertUNComtradeMaterialsTrade <- function(x) {
  
  suppressMessages(
    suppressWarnings(
      x <- toolCountryFill(x, fill = 0)
    )
  )
  return(x[as.character(getISOlist()), , ])
  
}
