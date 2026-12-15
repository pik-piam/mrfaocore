#' @title calcFAOBioenergy
#' @description Returns bioenergy production and consumption by fuel from the FAOSTAT Bioenergy domain (BE),
#' grouped into solid, liquid and gaseous biofuels.
#'
#' @details Only the individual fuels are returned. The FAO aggregates (Total Bioenergy, Solid, Liquid and
#' Gaseous biofuels) are only used to check that the fuels add up. Totals are available via
#' detail = "groups" (solid, liquid, gaseous) and detail = "total" (all fuels), or with detail = "items" via
#' `dimSums(x, dim = 3.3)` (groups) and `dimSums(x, dim = c(3.2, 3.3))` (total).
#'
#' Charcoal is produced from fuelwood, and the wood used for it is already part of fuelwood production. FAO
#' therefore excludes charcoal from production totals but includes it in consumption totals. To keep the
#' fuels additive, production of charcoal is set to 0 in the solid group and can be reported in a separate
#' "memo" group instead. Summing production over all non-memo items gives the primary biomass produced for
#' energy in a country. Trade of bioenergy carriers is not included, nor are the feedstocks of liquid
#' biofuels and biogases, which are not part of the dataset.
#'
#' Missing values in the FAO data are set to 0 in [convertFAO_online()] and cannot be distinguished from
#' reported zeros.
#'
#' @param detail "items" (element.group.item), "groups" (element.group) or "total" (element)
#' @param memo if TRUE, charcoal production is returned in the group "memo" (consumption.memo.charcoal is
#' always 0). It must not be added to the other groups. Ignored for detail = "total".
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

  if (!detail %in% c("items", "groups", "total")) {
    stop("detail must be one of 'items', 'groups' or 'total'")
  }

  mapping <- toolGetMapping("FAOitems_bioenergy.csv", type = "sectoral", where = "mrfaocore")
  elements <- c("Energy_production_(TJ)" = "production", "Energy_consumption_(TJ)" = "consumption")
  aggregates <- c("6529" = "solid", "6528" = "liquid", "6530" = "gaseous", "6527" = "total")

  # convert TJ to EJ, rename elements, move them to the first data dimension,
  # select items by FAO code and rename them
  .prepare <- function(data, codes, newNames) {
    if (!all(getItems(data, dim = 3.2) %in% names(elements))) {
      stop("Unknown elements in FAO Bioenergy data: ",
           paste(setdiff(getItems(data, dim = 3.2), names(elements)), collapse = ", "))
    }
    data <- data * 1e-6
    getItems(data, dim = 3.2) <- elements[getItems(data, dim = 3.2)]
    data <- dimOrder(data, c(2, 1), dim = 3)

    itemCodes <- sub("\\|.*$", "", getItems(data, dim = 3.2))
    missingItems <- setdiff(codes, itemCodes)
    if (length(missingItems) > 0) {
      stop("Items missing in FAO Bioenergy data: ", paste(missingItems, collapse = ", "))
    }
    # getItems<- with a named vector maps old to new names
    oldNames <- getItems(data, dim = 3.2)[match(codes, itemCodes)]
    data <- data[, , oldNames]
    getItems(data, dim = 3.2) <- setNames(newNames, oldNames)
    return(data)
  }

  # individual fuels as element.group.item, in the order of the mapping
  .components <- function(data) {
    x <- .prepare(data, mapping$ItemCode, paste(mapping$group, mapping$item, sep = "_"))
    getNames(x) <- sub("_", ".", getNames(x), fixed = TRUE)  # split group and item into separate dimensions
    getSets(x) <- c("region", "year", "element", "group", "item")
    x <- x[, , as.vector(t(outer(unname(elements), paste(mapping$group, mapping$item, sep = "."), paste, sep = ".")))]
    return(x)
  }

  # warn if the fuels do not add up to the FAO aggregates. This has to be done on unconverted data, as
  # toolISOhistorical in convertFAO_online splits historical countries (e.g. Sudan (former)) separately
  # for every item, so that fuels and aggregates no longer match in the successor countries
  .checkAggregates <- function(raw) {
    raw[is.na(raw)] <- 0
    fuels <- .components(raw)
    fuels[, , "production.solid.charcoal"] <- 0
    own <- mbind(dimSums(fuels, dim = 3.3),
                 add_dimension(dimSums(fuels, dim = c(3.2, 3.3)), dim = 3.2, nm = "total"))
    fao <- .prepare(raw, names(aggregates), unname(aggregates))[, , getNames(own)]
    deviation <- abs(own - fao)
    tolerance <- pmax(1e-6, 1e-4 * abs(fao))  # 1 TJ or 0.01 %
    if (any(deviation > tolerance)) {
      warning("Bioenergy fuels do not add up to FAO aggregates in ", sum(deviation > tolerance),
              " cases (largest deviation ", signif(max(deviation), 3), " EJ). Check FAOitems_bioenergy.csv.")
    }
    return(invisible(NULL))
  }

  .checkAggregates(readSource("FAO_online", "Bioenergy", convert = FALSE))

  x <- .components(readSource("FAO_online", "Bioenergy"))

  # charcoal production is already contained in fuelwood production
  charcoal <- x[, , "production.solid.charcoal"]
  x[, , "production.solid.charcoal"] <- 0

  if (detail == "groups") {
    x <- dimSums(x, dim = 3.3)
  } else if (detail == "total") {
    x <- dimSums(x, dim = c(3.2, 3.3))
  }

  if (memo && detail != "total") {
    getItems(charcoal, dim = 3.2) <- "memo"
    if (detail == "groups") {
      charcoal <- dimSums(charcoal, dim = 3.3)
    }
    charcoalConsumption <- charcoal
    getItems(charcoalConsumption, dim = 3.1) <- "consumption"
    x <- mbind(x, charcoal, charcoalConsumption * 0)
  }

  return(list(x           = x,
              weight      = NULL,
              unit        = "EJ/yr",
              min         = 0,
              description = paste("Bioenergy production and consumption by fuel from FAOSTAT (BE).",
                                  "Charcoal production is excluded from the solid group",
                                  "as it is already contained in fuelwood production.")))
}
