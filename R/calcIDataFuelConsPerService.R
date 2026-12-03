#' calcIDataFuelConsPerService
#'
#' @return  Magpie object
#'
#' @author Michael Madianos
#' @examples
#' \dontrun{
#' a <- calcOutput(type = "IDataFuelConsPerService", aggregate = FALSE)
#' }
#'
#' @importFrom dplyr filter left_join mutate select %>% n_distinct
#' @importFrom quitte as.quitte interpolate_missing_periods

calcIDataFuelConsPerService <- function() {
  INDDOM <- toolGetMapping("INDDOM.csv",
    type = "blabla_export",
    where = "mrprom",
  )$INDDOM

  SFCGlobal <- calcOutput(type = "IDataIronSteelSFC", aggregate = FALSE) %>%
    as.quitte() %>%
    rename(dsbs = variable) %>%
    select(dsbs, ind_servs, inditech, ef, value) %>%
    rename(SFC = value)

  sharesEF <- calcOutput("iProductionIS", aggregate = FALSE) %>%
    as.quitte() %>%
    rename(prod = value) %>%
    select(region, period, dsbs, ind_servs, inditech, prod) %>%
    full_join(SFCGlobal, by = c("dsbs", "ind_servs", "inditech"), relationship = "many-to-many") %>%
    mutate(
      prod = ifelse(dsbs == "IS", prod, prod + 1e-6),
      value = prod * SFC
    ) %>%
    group_by(region, period, dsbs, ef) %>%
    mutate(value = value / sum(value, na.rm = T)) %>%
    ungroup() %>%
    select(region, period, dsbs, ind_servs, inditech, ef, value) %>%
    # FIXME: No production is transaltes to 0 fuel consumption
    mutate(value = ifelse(is.nan(value), 0, value))

  fuel <- calcOutput(type = "IFuelCons2", aggregate = FALSE) %>%
    as.quitte() %>%
    select(region, period, dsbs, ef, value) %>%
    filter(dsbs %in% INDDOM) %>%
    right_join(
      sharesEF,
      by = c("region", "period", "dsbs", "ef"),
      relationship = "many-to-many"
    ) %>%
    mutate(
      value.x = ifelse(is.na(value.x), 0, value.x),
      value = value.x * value.y
    ) %>%
    select(-c("value.x", "value.y")) %>%
    as.quitte() %>%
    as.magpie()

  list(
    x = fuel,
    weight = NULL,
    unit = "Mtoe",
    description = "Fuel consumption per service"
  )
}
