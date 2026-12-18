#' Calculates the buildings floor area
#'
#' Floor space per capita of the EDGE-B regions is disaggregated to countries with the relative floor space per
#' capita from the EDGE-B floor space regression (see \link{calcCeFloorspaceWeightsEDGEB}), which includes the
#' scenario-dependent change of the income elasticity. If a scenario defines a cap on the floor space per capita,
#' it is applied to the countries after 2025 (see \link{toolDisaggregateCapped}).
#' Before the first EDGE-B year, floor space per capita is backcast with the same regression:
#' it is proportional to \code{gdppop^a * density^b} (residential) and \code{gdppop^a} (commercial),
#' scaled to the first EDGE-B year of each country (see \link{toolBackcastByReference}).
#' Absolute floor space is obtained by multiplying with the MFA population (see \link{calcCoPopulation}).
#'
#' @param perCapita Logical. If TRUE, floor space is returned per capita.
#' @param scenarios EDGE-B scenarios (character vector or string). Available: "SSP1", "SSP2", "SSP3", "SSP4", "SSP5".
#' @param collapse Logical. If TRUE, redundant dimensions (e.g. scenario if only one requested) are removed.
#' @param smooth Logical. If TRUE, data is smoothed using spline interpolation
#' (see \link{toolHistoricallyConsistentSmoothing}); smoothed historical values are identical across scenarios.
#' @param dof Integer. Degrees of freedom for spline interpolation.
#' @author Bennet Weiss
calcCeFloorspace <- function(perCapita = FALSE, scenarios = "SSP2", collapse = TRUE, smooth = FALSE, dof = 8) {
  # Read floor space per capita (m2/cap) from EDGE-Buildings on its native regions
  mapping <- toolGetMapping("regionmappingEdgeBuildings.csv", type = "regional", where = "mrcommonsenergy",
                            returnPathOnly = TRUE)
  floorspace_pc <- calcOutput("Floorspace", scenario = scenarios, perCap = TRUE,
                              regionmapping = mapping, aggregate = "RegionCodeEUR_ETP")

  # Remove buildings total
  floorspace_pc <- floorspace_pc[, , "buildings", invert = TRUE]

  # Disaggregate to countries with the EDGE-B floor space regression and apply the scenario's cap
  scens <- getItems(floorspace_pc, dim = "scenario")
  floorspace_years <- getYears(floorspace_pc)
  relativeFloorspace <- calcOutput("CeFloorspaceWeightsEDGEB", scenarios = scens, aggregate = FALSE)
  pop <- calcOutput("CoPopulation", scenarios = scens, collapse = FALSE, aggregate = FALSE)[, floorspace_years]

  capStartYear <- 2025
  params <- toolCeFloorspaceParams(scens)
  cap <- params[, , c("floorspaceCap_residential", "floorspaceCap_commercial")]
  getNames(cap) <- sub("floorspaceCap_", "", getNames(cap))
  getSets(cap) <- c("region", "year", "scenario", "variable")

  floorspace_pc <- toolDisaggregateCapped(
    floorspace_pc,
    rel = mapping,
    from = "RegionCodeEUR_ETP",
    to = "CountryCode",
    weight = pop * relativeFloorspace[, floorspace_years],
    pop = pop,
    cap = cap,
    speed = collapseDim(params[, , "speed"], dim = 3.2),
    startYear = capStartYear
  )

  # interpolate linearly to yearly data, optional smoothing uses spline anyways
  floorspace_years <- getYears(floorspace_pc, as.integer = TRUE)
  floorspace_pc <- toolInterpolate(
    floorspace_pc,
    years = seq(floorspace_years[1], floorspace_years[length(floorspace_years)], 1),
    type = "linear"
  )

  # backcast before the first EDGE-B year with the EDGE-B regression;
  # maxN = 1 joins continuously
  floorspace_pc <- toolBackcastByReference(floorspace_pc, ref = relativeFloorspace, maxN = 1)

  # enforce MFA naming convention
  getNames(floorspace_pc) <- gsub("commercial", "Commercial", getNames(floorspace_pc))
  getNames(floorspace_pc) <- gsub("residential", "Residential", getNames(floorspace_pc))

  # smooth if requested
  if (smooth) {
    # smooth data while keeping the historical period identical across scenarios
    refScenario <- if ("SSP2" %in% scens) "SSP2" else scens[1]
    floorspace_pc <- toolHistoricallyConsistentSmoothing(
      floorspace_pc,
      refScenario = refScenario,
      dof = dof,
      # data beyond 2100 is not smoothed due to low data quality, but joined continuously
      lastSmoothedYear = 2100
    )
  }

  # convert to absolute floor space (m2) with the MFA population unless per capita is requested
  pop <- calcOutput("CoPopulation", scenarios = scens, collapse = FALSE, smooth = smooth, dof = dof,
                    aggregate = FALSE)[, getYears(floorspace_pc)]
  if (perCapita) {
    x <- floorspace_pc
    unit <- "m2/cap"
    weight <- pop
  } else {
    x <- floorspace_pc * pop
    unit <- "m2"
    weight <- NULL
  }

  # Remove redundant dimensions (e.g. scenario, if only one is given)
  if (collapse) {
    x <- collapseDim(x)
    if (!is.null(weight)) {
      weight <- collapseDim(weight)
    }
  }

  # Output
  smooth_suffix <- if (smooth) " and spline smoothed." else "."
  description <- paste0(
    "Floor area ", if (perCapita) "per capita " else "", "calculated from EDGE-B. ",
    "EDGE-B regions are disaggregated to countries with the EDGE-B floor space regression, ",
    "including the scenario-dependent income elasticity and floor space cap. ",
    "Data pre-1990 is backcast with the EDGE-B floor space regression on GDP per capita and population density. ",
    "Interpolated linearly to yearly data",
    smooth_suffix
  )
  scenario_note <- if (length(scenarios) == 1 && collapse) "" else ",Driver Scenario"
  note <- paste0("dimensions: (Time,Region", scenario_note, ",Common End Use,value)")
  output <- list(
    x = x,
    weight = weight,
    unit = unit,
    description = description,
    note = note
  )
  return(output)
}
