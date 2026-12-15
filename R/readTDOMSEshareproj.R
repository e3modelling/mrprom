#' readTDOMSEshareproj
#'
#' @param subtype string.
#'
#' @return magpie object
#'
#' @author Fotis Sioutas
#'
#' @examples
#' \dontrun{
#' TDOMSE <- readSource("TDOMSEshareproj", subtype = "Shares")
#' }
#'
#' @importFrom quitte as.quitte interpolate_missing_periods
#' @importFrom dplyr %>% filter mutate group_by ungroup full_join select rename
#' @importFrom tidyr separate_rows
#'

readTDOMSEshareproj <- function(subtype) {

  if (subtype == "Shares") {

    # EFS -> EF mapping (one row per EFS)
    EFtoEFS <- toolGetMapping(
      name = "EFtoEFS.csv",
      type = "blabla_export",
      where = "mrprom"
    ) %>%
      separate_rows("EFS", sep = ",") %>%
      mutate(EFS = trimws(EFS), EF = trimws(EF)) %>%
      rename(ef = "EF", efs = "EFS") %>%
      as.data.frame()

    # aggregate a magpie object from EFS to EF (dim 3.2 = "fuel")
    toEF <- function(x) {

      # split BMSWAS 50/50 into WOODFUEL and WASTE (as in the original code)
      if ("BMSWAS" %in% getItems(x, 3.2)) {
        WOODFUEL <- x[, , list(fuel = "BMSWAS")] / 2
        getItems(WOODFUEL, 3.2) <- "WOODFUEL"
        WASTE <- x[, , list(fuel = "BMSWAS")] / 2
        getItems(WASTE, 3.2) <- "WASTE"
        x <- mbind(x[, , list(fuel = setdiff(getItems(x, 3.2), c("BMSWAS", "WOODFUEL", "WASTE")))],
                   WOODFUEL, WASTE)
      }

      dropped <- setdiff(getItems(x, 3.2), EFtoEFS$efs)
      if (length(dropped) > 0) {
        message("readTDOMSEshareproj: fuels not in EF mapping, dropped: ",
                paste(dropped, collapse = ", "))
      }

      # indicator of non-NA cells, used to keep all-NA EFs as NA
      cnt <- x
      cnt[, , ] <- as.numeric(!is.na(as.array(x)))

      x[is.na(x)] <- 0

      agg <- toolAggregate(x, rel = EFtoEFS, from = "efs", to = "ef",
                           dim = 3.2, partrel = TRUE)
      cnt <- toolAggregate(cnt, rel = EFtoEFS, from = "efs", to = "ef",
                           dim = 3.2, partrel = TRUE)
      agg[cnt == 0] <- NA

      # make sure every EF exists, even if none of its EFS were in x
      agg <- add_columns(agg, addnm = setdiff(unique(EFtoEFS$ef), getItems(agg, 3.2)),
                         dim = 3.2, fill = NA)
      agg
    }

    a <- readSource("TSharesDOMSE", subtype = "Shares")
    a <- add_columns(a, addnm = "AG", dim = "variable", fill = NA)

    b <- readSource("TSharesDOMSE", subtype = "PrimesSharesExtension")
    b <- b[, getYears(a), ]
    getItems(b, 3.2)[getItems(b, 3.2) %in% c("GDO", "GSL", "KRS")] <- c("FGDO", "FGSL", "FKRS")

    x <- mbind(toEF(a), toEF(b))
  }

  if (subtype == "Projections") {
    IFuelCons2 <- calcOutput(type = "IFuelCons2", aggregate = TRUE, regionmapping = "regionmappingOPDEV5.csv")
    IFuelCons2 <- dimSums(IFuelCons2, 3.2)[, , c("AG", "SE", "HOU")]
    c <- readSource("TSharesDOMSE", subtype = "Projections")
    d <- readSource("TSharesDOMSE", subtype = "growthPrimesBalancesStepWiseExtension")
    c <- add_columns(c, addnm = "AG", dim = "variable", fill = NA)
    x <- mbind(c, d)
    x <- as.quitte(x)
    IFuelCons2 <- as.quitte(IFuelCons2) %>%
      select(-c("variable")) %>% rename(variable = "dsbs") %>%
      interpolate_missing_periods(period = seq(2010, 2100, 1), expand.values = TRUE)

    y <- as.quitte(x) %>%
      group_by(region, variable) %>%
      mutate(value = cumprod(1 + value)) %>% ungroup()

    combinedf <- full_join(y, IFuelCons2, by = c("region", "period", "variable", "model", "scenario", "unit")) %>%
      mutate(value = ifelse(period <= 2023, value.y, value.x * value.y)) %>%
      select(region, period, variable, value) %>% filter(period >= 2024)

    x <- as.quitte(combinedf)
    x <- as.magpie(x)
  }

  list(x = x,
       weight = NULL,
       description = c(category = "TDOMSE",
                       type = "TDOMSE",
                       filename = "TDOMSE",
                       `Indicative size (MB)` = 0,
                       dimensions = "3D",
                       unit = "shares, projections",
                       Confidential = "E3M"))
}