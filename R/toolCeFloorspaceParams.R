#' Scenario parameters of the EDGE-B floor space projection
#'
#' Reads the scenario parameters of the EDGE-B floor space projection that are needed to reproduce the
#' scenario-dependent country differences within the EDGE-B regions. The values are taken from the EDGE-B
#' configuration (\code{config_remind.csv}, data version 2.11) and stored in
#' \code{floorspaceScenarioParams.csv}.
#'
#' \describe{
#'   \item{econCoef_floorspace}{Factor on the income elasticity of floor space, reached in 2070.}
#'   \item{econCoef_floorspace_lowIncome}{Same factor for the low income EDGE-B regions
#'     (AFR, IND and OAS), which differ in some scenarios.}
#'   \item{speed}{Year in which the excess over a floor space cap is fully removed.
#'     Only needed if a cap is defined.}
#'   \item{floorspaceCap_residential, floorspaceCap_commercial}{Upper limit of the floor space per capita
#'     in m2/cap. \code{NA} means no cap.}
#' }
#'
#' @param scenarios Character vector of scenarios, a subset of the scenarios in the parameter file.
#' @returns Magpie object with the global region "GLO" and the scenario and parameter as data dimensions.
#' The parameters are constant over time, so the object has no years and is broadcast over the years of other
#' magpie objects.
#' @author Bennet Weiss
toolCeFloorspaceParams <- function(scenarios) {
  params <- toolGetMapping("floorspaceScenarioParams.csv", where = "mrmfa")

  unknownScenarios <- setdiff(scenarios, params$scenario)
  if (length(unknownScenarios) > 0) {
    stop("No EDGE-B floor space parameters for scenario(s): ", paste(unknownScenarios, collapse = ", "))
  }

  params <- params[match(scenarios, params$scenario), ]
  values <- as.matrix(params[, setdiff(colnames(params), "scenario"), drop = FALSE])

  new.magpie(
    cells_and_regions = "GLO",
    years = NULL,
    names = paste(rep(scenarios, times = ncol(values)), rep(colnames(values), each = nrow(values)), sep = "."),
    fill = as.vector(values),
    sets = c("region", "year", "scenario", "parameter")
  )
}
