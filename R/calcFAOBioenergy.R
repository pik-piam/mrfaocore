#' @title calcFAOBioenergy
#' @description Returns bioenergy production and consumption by fuel from the FAOSTAT Bioenergy domain (BE).
#' Only the individual fuels are returned, grouped into solid, liquid and gaseous biofuels, so that group and
#' total values can be obtained with \code{dimSums}. The FAO aggregates (Total Bioenergy, Solid, Liquid and
#' Gaseous biofuels) are only used to check that the components add up.
#'
#' Charcoal is produced from fuelwood, and the wood used for it is already part of fuelwood production. FAO
#' therefore excludes charcoal from production totals but includes it in consumption totals. To keep the
#' components additive, production of charcoal is set to 0 in the solid group and reported in a separate
#' "memo" group instead. Summing production over all non-memo items gives the total primary biomass used
#' for energy (excluding feedstocks of liquid biofuels and biogases, which are not part of the dataset).
#'
#' @param detail "items" (element.group.item), "groups" (element.group) or "total" (element)
#' @param memo if TRUE, charcoal production is returned in the group "memo". It must not be added to the
#' other groups. Ignored for detail = "total".
#' @return List of magpie objects with results on country level, weight on country level, unit and description.
#' @author Robert Salzwedel
#' @seealso [readFAO_online()]
#' @examples
#' \dontrun{
#' calcOutput("FAOBioenergy")
#' calcOutput("FAOBioenergy", detail = "groups", aggregate = FALSE)[, , "production"]
#' }
#'
calcFAOBioenergy <- function(detail = "items", memo = FALSE) {

  if (!detail %in% c("items", "groups", "total")) stop("detail must be one of 'items', 'groups' or 'total'")

  data <- readSource("FAO_online", "Bioenergy")
  mapping <- toolGetMapping("FAOitems_bioenergy.csv", type = "sectoral", where = "mrfaocore")

  # ---- rename elements and move them to the first data dimension ----
  elements <- c("Energy_production_(TJ)" = "production", "Energy_consumption_(TJ)" = "consumption")
  if (!all(getItems(data, dim = 3.2) %in% names(elements))) {
    stop("Unknown elements in FAO Bioenergy data: ",
         paste(setdiff(getItems(data, dim = 3.2), names(elements)), collapse = ", "))
  }
  getItems(data, dim = 3.2) <- elements[getItems(data, dim = 3.2)]
  data <- dimOrder(data, c(2, 1), dim = 3)

  itemCodes <- sub("\\|.*$", "", getItems(data, dim = 3.2))
  # select items by code and rename them (getItems<- with a named vector maps old to new names)
  .selectCodes <- function(codes, newNames) {
    oldNames <- getItems(data, dim = 3.2)[match(codes, itemCodes)]
    out <- data[, , oldNames]
    getItems(out, dim = 3.2) <- setNames(newNames, oldNames)
    return(out)
  }

  # ---- components: element.group.item ----
  missingItems <- setdiff(mapping$ItemCode, itemCodes)
  if (length(missingItems) > 0) {
    stop("Items from FAOitems_bioenergy.csv missing in FAO Bioenergy data: ", paste(missingItems, collapse = ", "))
  }
  x <- .selectCodes(mapping$ItemCode, paste(mapping$group, mapping$item, sep = "_"))
  getNames(x) <- sub("_", ".", getNames(x), fixed = TRUE)  # split group and item into separate dimensions
  getSets(x) <- c("region", "year", "element", "group", "item")
  x <- x[, , as.vector(t(outer(unname(elements), paste(mapping$group, mapping$item, sep = "."), paste, sep = ".")))]

  # charcoal production is already contained in fuelwood production
  charcoal <- x[, , "production.solid.charcoal"]
  x[, , "production.solid.charcoal"] <- 0

  # ---- check components against FAO aggregates ----
  aggregates <- c("6529" = "solid", "6528" = "liquid", "6530" = "gaseous", "6527" = "total")
  if (!all(names(aggregates) %in% itemCodes)) stop("FAO aggregates missing in FAO Bioenergy data")
  fao <- .selectCodes(names(aggregates), unname(aggregates))
  own <- mbind(dimSums(x, dim = 3.3), add_dimension(dimSums(x, dim = c(3.2, 3.3)), dim = 3.2, nm = "total"))
  deviation <- abs(own - fao[, , getNames(own)])
  tolerance <- pmax(1, 1e-4 * abs(fao[, , getNames(own)]))
  if (any(deviation > tolerance)) {
    warning("Bioenergy components do not add up to FAO aggregates in ", sum(deviation > tolerance),
            " cases (largest deviation ", round(max(deviation)), " TJ). Check FAOitems_bioenergy.csv.")
  }

  # ---- select output ----
  if (detail == "groups") {
    x <- dimSums(x, dim = 3.3)
  } else if (detail == "total") {
    x <- dimSums(x, dim = c(3.2, 3.3))
  }

  if (memo && detail != "total") {
    getItems(charcoal, dim = 3.2) <- "memo"
    if (detail == "groups") charcoal <- dimSums(charcoal, dim = 3.3)
    charcoalConsumption <- charcoal
    getItems(charcoalConsumption, dim = 3.1) <- "consumption"
    x <- mbind(x, charcoal, charcoalConsumption * 0)
  }

  x <- x * 1e-6  # TJ to EJ

  return(list(x           = x,
              weight      = NULL,
              unit        = "EJ/yr",
              min         = 0,
              description = paste("Bioenergy production and consumption by fuel from FAOSTAT (BE).",
                                  "Charcoal production is excluded from the solid group",
                                  "as it is already contained in fuelwood production.")))
}
