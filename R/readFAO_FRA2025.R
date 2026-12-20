#' Read FRA2025
#'
#' Read-in an FRA (forest resource assessment) dataset from 2025.
#' Three subtypes are added compared to FRA2020: expansion, afforestation, net_change.
#' Three files are required for running: FRA_Years_2025.csv, Annual_2025.csv and Intervals_2025.csv.
#'
#' @param subtype data subtype. Available subtypes: forest_area, deforestation, growing_stock, biomass_stock,
#' carbon_stock, management, disturbance, forest_fire, expansion, afforestation, net_change,
#' forest_area_reported (1 where a forest area variable is reported, 0 where it is blank),
#' growing_stock_reported (the same for growing stock)
#' @return Magpie object of the FRA 2025 data
#' @author Simin Yu, Florian Humpenoeder
#' @seealso [readSource()]
#' @examples
#' \dontrun{
#' a <- readSource("FRA2025", "growing_stock")
#' }
#'
#' @importFrom magclass as.magpie getItems
#' @export


readFRA2025 <- function(subtype) { # nolint: cyclocomp_linter.
  # Check if the files are available
  requiredFiles <- c("FRA_Years_2025.csv", "Annual_2025.csv", "Intervals_2025.csv")
  missingFiles <- requiredFiles[!file.exists(requiredFiles)]
  if (length(missingFiles) > 0) {
    stop("The following required files are missing:\n  ", paste(missingFiles, collapse = "\n  "))
  }

  # Read data files and normalize column names
  naStrings <- c("", " ", "NA", ".")
  yearsData <- read.csv("FRA_Years_2025.csv", header = TRUE, dec = ".", na.strings = naStrings,
                        stringsAsFactors = FALSE)
  annualData <- read.csv("Annual_2025.csv", header = TRUE, dec = ".", na.strings = naStrings,
                         stringsAsFactors = FALSE)
  intervalsData <- read.csv("Intervals_2025.csv", header = TRUE, dec = ".", na.strings = naStrings,
                            stringsAsFactors = FALSE)

  colnames(yearsData) <- gsub("^X", "", colnames(yearsData))
  colnames(annualData) <- gsub("^X", "", colnames(annualData))
  colnames(intervalsData) <- gsub("^X", "", colnames(intervalsData))

  subtypeList <- c("forest_area", "deforestation", "growing_stock", "biomass_stock", "carbon_stock", "management",
                   "disturbance", "forest_fire", "expansion", "afforestation", "net_change", "forest_area_reported",
                   "growing_stock_reported")
  if (!(subtype %in% subtypeList)) {
    stop("Invalid or unsupported subtype ", subtype, ". Accepted subtypes are ",
         paste(subtypeList, collapse = ", "), ". Choose one of the accepted subtype.")
  }

  # Clean missing/ partial data
  cleanData <- function(mp) {
    varCount <- length(getNames(mp))
    yrCount <- length(getYears(mp))
    missingData <- 0
    partialData <- 0
    for (j in getItems(mp, dim = 1.1)) {
      for (i in seq_len(varCount)) {
        naCount <- as.numeric(apply(mp[j, , i], 1, function(x) sum(is.na(x))))
        if (naCount == yrCount) {
          missingData <- missingData + 1
          mp[j, , i] <- 0
        } else if (naCount > 0 && naCount < yrCount) {
          partialData <- partialData + 1
          mp[j, , i][is.na(mp[j, , i])] <- mean(as.numeric(as.vector(mp[j, , i])), na.rm = TRUE)
        }
      }
    }
    if (missingData > 0) {
      message(missingData, " missing data points. Such data will be set to 0.")
    }
    if (partialData > 0) {
      message(partialData, " partial data points. Such data will be set to mean value of reported data.")
    }
    colnames(mp) <- gsub("^X", "y", colnames(mp))

    return(mp)
  }

  # Select columns by identifier prefixes and strip prefixes
  selectAndStrip <- function(df, patterns) {
    vars <- grep(paste(patterns, collapse = "|"), colnames(df), value = TRUE)
    idCols <- c("iso3", "year")
    sel <- df[, colnames(df) %in% c(idCols, vars), drop = FALSE]
    for (p in patterns) {
      colnames(sel) <- gsub(p, "", colnames(sel))
    }
    return(sel)
  }

  # Convert interval data, mapping periods to their starting years and interpolating the pseudo years.
  convertIntervals <- function(intervals, indicatorCol, subtypeName) {
    # Keep only needed columns
    intervals <- intervals[, c("iso3", "year", indicatorCol)]
    intervals <- intervals[!is.na(intervals$iso3) & intervals$iso3 != "" &
                             !is.na(intervals$year) & intervals$year != "", , drop = FALSE]

    # Map periods to starting years
    intervals$y_start <- vapply(intervals$year, function(period) {
      if (grepl("-", period)) {
        start <- as.numeric(sub("-.*", "", period))
        return(start)
      } else {
        return(as.numeric(period))
      }
    }, numeric(1))
    countries <- unique(intervals$iso3)
    startYears <- sort(unique(intervals$y_start))
    wideDf <- data.frame(iso3 = countries, stringsAsFactors = FALSE)
    for (startYear in startYears) {
      wideDf[[paste0("y", startYear)]] <- NA_real_
    }
    # Fill in values from original periods
    for (c in countries) {
      subdf <- intervals[intervals$iso3 == c, , drop = FALSE]
      for (i in seq_len(nrow(subdf))) {
        colname <- paste0("y", subdf$y_start[i])
        wideDf[wideDf$iso3 == c, colname] <- as.numeric(subdf[[indicatorCol]][i])
      }
    }

    # Add midpoints by copying preceding period's value
    # 1990-2000 → y1995, 2000-2010 → y2005, 2020-2025 → y2025
    if ("y1990" %in% colnames(wideDf)) {
      wideDf$y1995 <- wideDf$y1990
    }
    if ("y2000" %in% colnames(wideDf)) {
      wideDf$y2005 <- wideDf$y2000
    }
    if ("y2020" %in% colnames(wideDf)) {
      wideDf$y2025 <- wideDf$y2020
    }

    # Convert to magpie object
    series <- as.magpie(wideDf)
    series <- setNames(series, subtypeName)

    # Sort the years
    years <- getYears(series)
    sortedYears <- paste0("y", sort(as.numeric(sub("^y", "", years))))
    series <- series[, sortedYears, , drop = FALSE]
    return(series)
  }

  # a "_reported" subtype gives 1 where a variable has a value for the year (0 included), 0 where it is blank
  reportedOnly <- grepl("_reported$", subtype)
  fillBlanks <- function(values) {
    if (reportedOnly) {
      values[] <- as.numeric(!is.na(values))
      return(values)
    }
    return(cleanData(values))
  }

  out <- NULL
  switch(
    sub("_reported$", "", subtype),
    forest_area = {
      # Unit is 1000 ha
      ids <- c("1a_", "1b_", "1c_", "1d_", "1e_")
      data <- selectAndStrip(yearsData, ids)
      out <- as.magpie(data, spatial = "iso3")
      out <- fillBlanks(out)
    },
    growing_stock = {
      # Unit is m3/ha or million m3
      ids <- c("2a_")
      data <- selectAndStrip(yearsData, ids)
      out <- as.magpie(data, spatial = "iso3")
      out <- fillBlanks(out)
    },
    biomass_stock = {
      # Unit is tDM/ha
      ids <- c("2c_")
      data <- selectAndStrip(yearsData, ids)
      out <- as.magpie(data, spatial = "iso3")
      out <- cleanData(out)
    },
    carbon_stock = {
      # Unit is tC/ha
      ids <- c("2d_")
      data <- selectAndStrip(yearsData, ids)
      # Following 2020, "2d_soil_depth_cm" is not needed hence dropped
      dropIdx <- grep("soil_depth", colnames(data))
      if (length(dropIdx) > 0) {
        data <- data[, -dropIdx, drop = FALSE]
      }
      out <- as.magpie(data, spatial = "iso3")
      out <- cleanData(out)
    },
    management = {
      # Unit is 1000 ha
      ids <- c("3a_tot_")
      data <- selectAndStrip(yearsData, ids)
      out <- as.magpie(data, spatial = "iso3")
      out <- cleanData(out)
    },
    disturbance = {
      # Unit is 1000 ha
      indicators <- intersect(colnames(annualData),
                              c("5a_insect", "5a_diseases", "5a_weather", "5a_other", "5b_fire_land"))
      out <- NULL
      for (ind in indicators) {
        dfTmp <- annualData[, c("iso3", "year", ind)]
        colnames(dfTmp)[3] <- ind
        # strip prefix
        cleanName <- sub("^5[ab]_", "", ind)
        mpTmp <- as.magpie(dfTmp)
        mpTmp <- setNames(mpTmp, cleanName)
        out <- if (is.null(out)) mpTmp else mbind(out, mpTmp)
      }
      out <- cleanData(out)
    },
    forest_fire = {
      # Unit is 1000 ha
      if (!("5b_fire_forest" %in% colnames(annualData))) {
        stop("No 5b_fire_forest found in annual file.")
      }
      dfTmp <- annualData[, c("iso3", "year", "5b_fire_forest")]
      mpTmp <- as.magpie(dfTmp)
      mpTmp <- setNames(mpTmp, "fire_forest")
      out <- cleanData(mpTmp)
    },
    deforestation = {
      # Unit is 1000 ha/yr
      out <- convertIntervals(intervalsData, "1d_deforestation", "deforestation")
    },
    expansion = {
      # Unit is 1000 ha/yr
      out <- convertIntervals(intervalsData, "1d_expansion", "expansion")
    },
    afforestation = {
      # Unit is 1000 ha/yr
      out <- convertIntervals(intervalsData, "1d_afforestation", "afforestation")
    },
    net_change = {
      # Unit is 1000 ha/yr
      out <- convertIntervals(intervalsData, "1d_nat_exp", "net_change")
    }
  )

  # Remove items matching junk (X0|X1|X2) as in FRA2020
  if (!is.null(out)) {
    items <- getItems(out, dim = 1.1)
    keepItems <- items[!grepl("X0|X1|X2", items)]
    if (length(keepItems) < length(items)) {
      out <- out[, , keepItems, drop = FALSE]
    }
  }

  return(out)
}
