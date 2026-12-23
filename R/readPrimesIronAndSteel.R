#' readPrimesIronAndSteel
#'
#' @return The read-in data into a magpie object.
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' a <- readSource("PrimesIronAndSteel")
#' }
#'
#' @importFrom quitte as.quitte
#' @importFrom dplyr mutate if_else if_all all_of filter select
#' @importFrom readxl read_excel
#' @importFrom tidyr pivot_wider pivot_longer fill
#' @importFrom tibble tibble

readPrimesIronAndSteel <- function() {
  
  files <- list.files(".")
  mapping <- list(
    openprom = c(
      "PrimesIronAndSteel"
    ),
    primes = c(
      "detmacro"
    )
  )
  
  files <- files[!(files %in% c(
    "VEU27REF2020upd_v1detinfo.xlsx","VEU28REF2020upd_v1detinfo.xlsx"
  ))]
  
  x <- NULL
  for (i in files) {
    print(paste("Reading file:", i))
    x1 <- lapply(mapping$primes, function(sheet) {
      x1 <- readIronAndSteel(i, sheet, mapping, files)
      return(x1)
    })
    x <- mbind(x, do.call(mbind, x1))
  }
  
  list(
    x = x,
    weight = NULL,
    description = c(
      category = "PrimesIronAndSteel",
      type = "PrimesIronAndSteel",
      filename = "VATREF2020upd_v1detinfo.xlsx",
      `Indicative size (MB)` = 30,
      dimensions = "4D",
      unit = "ktn",
      Confidential = "E3M"
    )
  )
}

# Helper ------------------------------------------------------------------------------------
readIronAndSteel <- function(excel_name, ex_sheet, map, files) {
  x1 <- read_excel(excel_name, sheet = ex_sheet)
  x1 <- x1[c(2,35), c(1, 4:18)]
  names(x1) <- x1[1, ]
  names(x1)[1] <- "subsector"
  x1 <- x1[-1, ]
  
  year_cols <- names(x1)[-1]
  
  x1 <- x1 %>% pivot_longer(!c("subsector"), names_to = "period", values_to = "value")
  
  
  x1["variable"] <- map$openprom[which(map$primes == ex_sheet)]
  x1["region"] <- substr(excel_name, 2, 3)
  
  suppressWarnings({
    x1[["region"]] <- toolCountry2isocode(x1[["region"]],
                                          mapping =
                                            c(
                                              "EU28" = "EU28",
                                              "EU27" = "EU27",
                                              "EU12" = "EU12",
                                              "EU15" = "EU15",
                                              "EU27noUK" = "EU27noUK",
                                              "EL" = "GRC"
                                            )
    )
  })
  
  x1["scenario"] <- substr(files[1], 4, 10)
  x1 <- as.quitte(x1)
  x1[["unit"]] <- "ktn"
  
  x1 <- filter(x1, !is.na(x1[["region"]]))
  x1 <- as.quitte(x1)
  x1 <- select(x1, - "subsector")
  x1 <- as.magpie(x1)
  
  return(x1)
}
