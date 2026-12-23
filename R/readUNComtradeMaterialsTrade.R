#' readIEA
#'
#' Read in IS Materials Trade from UN Comtrade.
#'
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("UNComtradeMaterialsTrade")
#' }
#'
#' @importFrom utils read.csv2
#' @importFrom dplyr filter
#' @importFrom quitte as.quitte
#' @importFrom utils read.csv
#' @importFrom dplyr bind_rows select mutate
#'
readUNComtradeMaterialsTrade <- function() {
  
  # Identify all CSV files
  files <- list.files(
    path = ".",
    pattern = "^UNComtrade-trade-statistics-official-CAHS-.*\\.csv$",
    full.names = TRUE
  )
  
  # Read and combine all CSV files
  x <- bind_rows(lapply(files, function(f) {
    read.csv(
      f,
      fileEncoding = "UTF-8",
      colClasses = "character"
    )
  }))
  
  # Select, rename and convert columns
  x <- x %>%
    select(
      period,
      region = reporterISO,
      variable = flowDesc,
      cmdCode,
      unit = qtyUnitAbbr,
      value = qty
    ) %>%
    mutate(
      period = as.integer(period),
      value = as.numeric(value)
    )
  
  x[["unit"]] <- "kg"
  
  x <- as.quitte(x) %>% as.magpie()
  
  
  list(x = x,
       weight = NULL,
       description = c(category = "IS Materials Trade from UN Comtrade",
                       type = "IS Materials Trade from UN Comtrade",
                       filename = "combined.csv",
                       `Indicative size (MB)` = 0.34,
                       dimensions = "3D",
                       unit = "varoius",
                       Confidential = "E3M"))
}
