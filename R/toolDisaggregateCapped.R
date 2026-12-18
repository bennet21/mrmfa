#' Disaggregate per capita data to countries with an upper limit
#'
#' Disaggregates regional per capita data to countries such that the population-weighted mean of the
#' countries equals the regional value (see \link[madrat]{toolAggregate}). After \code{startYear}, an upper
#' limit \code{cap} is applied to the countries. Countries above their limit are fixed at it and the remainder
#' of the regional total is distributed among the other countries in proportion to \code{weight}. This is
#' repeated until no country exceeds its limit.
#'
#' Like in EDGE-B, the limit of a country is the cap plus the excess of the country over the cap in
#' \code{startYear}, which decreases linearly to zero until the year \code{speed}. The population shares within a
#' region change over time, so the limits of a region can fall short of its regional total. In this case, the
#' limits of the region are scaled up until they hold the total. A warning is issued if this exceeds 1\% up to
#' \code{lastYear}. Afterwards, the regional data is an extrapolation, and the scaling is applied silently.
#'
#' @param x Magpie object with regional per capita data.
#' @param rel Region mapping, see \link[madrat]{toolAggregate}.
#' @param from Column of \code{rel} with the regions of \code{x}.
#' @param to Column of \code{rel} with the countries.
#' @param weight Magpie object with the country weights for the disaggregation, e.g. population times a
#' relative per capita value.
#' @param pop Magpie object with the country population.
#' @param cap Magpie object with the upper limit per capita. Must have the same data
#' dimensions as \code{x} (can have only one region and no or one year). \code{NA} or \code{Inf} means no limit.
#' @param speed Magpie object with the year in which the excess over the cap is fully removed per scenario
#' (can have only one region and no or one year). Only needed for scenarios with a cap.
#' @param startYear Last year without a cap.
#' @param lastYear Last year of the EDGE-B projection. The limits stay constant afterwards, as the EDGE-B regional
#' data is only extrapolated beyond.
#' @returns Magpie object with per capita data on country level.
#' @author Bennet Weiss
toolDisaggregateCapped <- function(x, rel, from, to, weight, pop, cap, speed, startYear = 2025, lastYear = 2100) {
  maxIterations <- 100
  maxScalingWithoutWarning <- 1.01

  total <- x * toolAggregate(pop, rel = rel, from = to, to = from)
  uncapped <- toolAggregate(total, rel = rel, weight = weight, from = from, to = to) / pop

  cap[is.na(cap)] <- Inf
  years <- getYears(x, as.integer = TRUE)
  futureYears <- years[years > startYear]
  if (all(is.infinite(as.vector(cap))) || length(futureYears) == 0) {
    return(uncapped)
  }
  if (!startYear %in% years) {
    stop("startYear must be one of the years of x.")
  }

  cappedScenarios <- sub("\\..*$", "", getNames(cap)[is.finite(as.vector(cap))])
  noSpeedScenarios <- getNames(speed)[is.na(as.vector(speed))]
  if (any(cappedScenarios %in% noSpeedScenarios)) {
    stop("A cap requires a convergence year (speed) for scenario(s): ",
         paste(intersect(cappedScenarios, noSpeedScenarios), collapse = ", "))
  }

  # share of the excess in startYear that is removed in each year, constant after lastYear
  yearValues <- new.magpie("GLO", futureYears, getNames(speed),
                           fill = rep(base::pmin(futureYears, lastYear), times = length(getNames(speed))))
  convergence <- (yearValues - startYear) / (speed - startYear)
  convergence[is.na(convergence)] <- 0
  convergence[convergence > 1] <- 1

  excess <- uncapped[, startYear, ] - cap
  excess[excess < 0] <- 0
  limit <- cap + excess * (1 - convergence)

  total <- total[, futureYears, ]
  weight <- weight[, futureYears, ]
  pop <- pop[, futureYears, ]
  uncappedFuture <- uncapped[, futureYears, ]

  # scale up the limits of regions that cannot hold the regional total
  popRegional <- toolAggregate(pop, rel = rel, from = to, to = from)
  scaling <- total / toolAggregate(limit * pop, rel = rel, from = to, to = from)
  scaling[!(scaling > 1)] <- 1
  projectedYears <- futureYears[futureYears <= lastYear]
  projectedScaling <- scaling[, projectedYears, ]
  if (length(projectedYears) > 0 && any(projectedScaling > maxScalingWithoutWarning)) {
    affected <- apply(as.array(projectedScaling) > maxScalingWithoutWarning, 1, any)
    warning("The limits of the cap are scaled up by up to ", round(100 * (max(projectedScaling) - 1), 1),
            "% to hold the regional floor space of ", paste(getItems(scaling, dim = 1)[affected], collapse = ", "))
  }
  scalingCountries <- toolAggregate(scaling * popRegional, rel = rel, weight = pop * (uncappedFuture * 0 + 1),
                                    from = from, to = to, zeroWeight = "allow") / pop
  scalingCountries[is.na(scalingCountries)] <- 1
  limit <- limit * scalingCountries
  limitFinite <- limit
  limitFinite[!is.finite(limitFinite)] <- 0

  # distribute the regional total, countries with capped = 1 are fixed at their limit
  .distribute <- function(capped) {
    remaining <- total - toolAggregate(capped * limitFinite * pop, rel = rel, from = to, to = from)
    allocation <- toolAggregate(remaining, rel = rel, weight = (1 - capped) * weight,
                                from = from, to = to, zeroWeight = "allow") / pop
    allocation[is.na(allocation)] <- 0
    allocation
  }

  capped <- uncappedFuture * 0
  for (iteration in seq_len(maxIterations)) {
    allocation <- .distribute(capped)
    exceeding <- allocation > limit
    exceeding[is.na(exceeding)] <- FALSE
    newlyCapped <- (1 - capped) * exceeding
    if (!any(newlyCapped > 0)) {
      break
    }
    capped <- capped + newlyCapped
  }
  if (iteration == maxIterations && any(newlyCapped > 0)) {
    warning("The distribution under the cap did not converge in ", maxIterations, " iterations.")
  }

  uncapped[, futureYears, ] <- (1 - capped) * allocation + capped * limitFinite
  return(uncapped)
}
