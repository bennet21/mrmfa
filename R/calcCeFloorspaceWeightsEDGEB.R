#' Relative floor space per capita for the disaggregation of EDGE-B floor space to countries
#'
#' Floor space per capita is assumed to follow the EDGE-B floor space regression
#' \code{log(m2cap) = c + a * log(gdppop) + b * log(density)} (residential) and
#' \code{log(m2cap) = c + a * log(gdppop)} (commercial), with the global coefficients
#' from \link[mredgebuildings]{calcFloorspacePast}. As in the EDGE-B projection, the income
#' elasticity changes from \code{a} to \code{a * f} between 2025 and 2070 along a logistic curve, where the
#' scenario-dependent factor \code{f} is read with \link{toolCeFloorspaceParams}. The changed elasticity only
#' acts on the income growth after 2025: the yearly change of the log floor space per capita is
#' \code{a(t) * d log(gdppop)}. Before 2025 the regression with the constant elasticity is used.
#'
#' The returned values are proportional to the floor space per capita of a country; the intercept and unit
#' factors cancel out in the disaggregation. Non-finite population densities (no surface area) are replaced
#' by the global mean as in \link[mredgebuildings]{calcDensity}.
#'
#' @param scenarios population and GDP scenarios (character vector or string).
#' @author Bennet Weiss
calcCeFloorspaceWeightsEDGEB <- function(scenarios = "SSP2") {
  # EDGE-B history ends in 2025, the elasticity reaches its final value in 2070
  startYear <- 2025
  fullConvergenceYear <- 2070
  lowIncomeRegions <- c("AFR", "IND", "OAS")

  pop <- calcOutput("CoPopulation", scenarios = scenarios, collapse = FALSE, aggregate = FALSE)
  gdppop <- calcOutput("CoGDP", perCapita = TRUE, scenarios = scenarios, collapse = FALSE, aggregate = FALSE)
  years <- getYears(pop, as.integer = TRUE)

  # population density
  surface <- collapseDim(calcOutput("Surface", aggregate = FALSE), dim = c(2, 3))
  density <- pop / surface
  density[!is.finite(density)] <- mean(density[is.finite(density)])

  # global regression coefficients, missing coefficients (density for commercial) are zero
  coefs <- calcOutput("FloorspacePast", returnPars = TRUE, aggregate = FALSE)
  getCoef <- function(term, sector) {
    name <- paste0(term, "_", sector)
    if (name %in% getNames(coefs)) as.numeric(coefs[, , name]) else 0
  }

  # factor on the income elasticity per country and scenario
  params <- toolCeFloorspaceParams(getItems(pop, dim = "scenario"))
  mapping <- toolGetMapping("regionmappingEdgeBuildings.csv", type = "regional", where = "mrcommonsenergy")
  isLowIncome <- new.magpie(getItems(pop, dim = 1), years, fill = 0)
  isLowIncome[intersect(mapping$CountryCode[mapping$RegionCodeEUR_ETP %in% lowIncomeRegions],
                        getItems(pop, dim = 1)), , ] <- 1
  elasticityFactor <- isLowIncome * collapseDim(params[, , "econCoef_floorspace_lowIncome"], dim = 3.2) +
    (1 - isLowIncome) * collapseDim(params[, , "econCoef_floorspace"], dim = 3.2)

  # share of the elasticity change that is reached, logistic like in EDGE-B
  logistic <- function(x) stats::plogis(x, location = 0.5, scale = 0.15)
  progress <- (base::pmin(base::pmax(years, startYear), fullConvergenceYear) - startYear) /
    (fullConvergenceYear - startYear)
  transition <- new.magpie("GLO", years, fill = (logistic(progress) - 0.5) / (logistic(1) - logistic(0)) + 0.5)

  # relative floor space per capita of a sector
  .calcShape <- function(sector) {
    gdppopExponent <- getCoef("log(gdppop)", sector)
    densityExponent <- getCoef("log(density)", sector)

    # elasticity over time, equals the regression elasticity until startYear
    elasticity <- gdppopExponent * (transition * elasticityFactor + (1 - transition))

    # the changed elasticity acts on the income growth after startYear only
    logGdppop <- log(gdppop)
    incomeTerm <- elasticity * logGdppop
    for (year in years[years > startYear]) {
      incomeTerm[, year, ] <- incomeTerm[, year - 1, ] +
        elasticity[, year, ] * (logGdppop[, year, ] - logGdppop[, year - 1, ])
    }

    sectorShape <- exp(incomeTerm + densityExponent * log(density))
    add_dimension(sectorShape, dim = 3.2, add = "variable", nm = sector)
  }

  shape <- mbind(.calcShape("residential"), .calcShape("commercial"))
  getSets(shape) <- c("region", "year", "scenario", "variable")

  return(list(
    x = shape,
    weight = NULL,
    unit = "1",
    description = "Relative floor space per capita for the disaggregation of EDGE-B floor space to countries."
  ))
}
