#' @title calcAWMSconfShrTargets
#' @description Share of confined manure nitrogen managed in each animal waste management system (AWMS),
#' with future scenarios built from target shares: absolute targets (for example the digester share) and
#' relative changes (for example the lagoon share) applied to each country's 2010 shares, with the rest
#' distributed in proportion to the 2010 shares. Scenarios: constant, ssp1 to ssp5 and transformation.
#' History (up to 2010) and the constant scenario are identical to [calcAWMSconfShr()]; the scenarios after
#' 2010 differ. MAgPIE reads this output as f55_awms_shr_targets.cs4.
#' @return List of magpie objects with results on country level, weight on country level, unit and description.
#' @author Michael Crawford, Edna J. Molina Bacca, Benjamin Leon Bodirsky
#' @seealso [calcAWMSconfShr()], [toolAWMSScenarioTargets()], [calcAWMSconfShrPast()]
#' @examples
#' \dontrun{
#' calcOutput("AWMSconfShrTargets")
#' }
#' @importFrom magpiesets findset

calcAWMSconfShrTargets <- function() {

  # Define historical AWMS confinement shares
  past <- findset("past")
  out <- calcOutput("AWMSconfShrPast", aggregate = FALSE)
  out <- toolHoldConstantBeyondEnd(out)
  out <- add_dimension(out, dim = 3.1, nm = "constant")

  # This calculation will be weighted by the Mt Nr manure excreted
  manureExcreted <- collapseNames(calcOutput("Excretion", aggregate = FALSE)[, past, "confinement"][, , "nr"])
  manureExcreted <- toolHoldConstantBeyondEnd(manureExcreted)

  out <- toolAWMSScenarioTargets(name        = "transformation",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2050", "y2100"),
                                 targetAWMS  = c("digester", "lagoon"),
                                 valuesAWMS  = list(c(0.10, 0.75),
                                                    c(0.35, 0.00),
                                                    c(0.70, 0.00)),
                                 typeAWMS    = c("target", "relative_change"),
                                 out)

  out <- toolAWMSScenarioTargets(name        = "ssp1",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2050", "y2100"),
                                 targetAWMS  = c("digester", "lagoon"),
                                 valuesAWMS  = list(c(0.10, 0.90),
                                                    c(0.30, 0.50),
                                                    c(0.50, 0.00)),
                                 typeAWMS    = c("target", "relative_change"),
                                 out)

  out <- toolAWMSScenarioTargets(name        = "ssp2",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2050", "y2100"),
                                 targetAWMS  = c("digester"),
                                 valuesAWMS  = list(c(0.10),
                                                    c(0.30),
                                                    c(0.50)),
                                 typeAWMS    = c("target"),
                                 out)

  out <- toolAWMSScenarioTargets(name        = "ssp3",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2050", "y2100"),
                                 targetAWMS  = c("lagoon"),
                                 valuesAWMS  = list(c(1.25),
                                                    c(1.50),
                                                    c(2.00)),
                                 typeAWMS    = c("relative_change"),
                                 out)

  out <- toolAWMSScenarioTargets(name        = "ssp4",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2050", "y2100"),
                                 targetAWMS  = c("digester"),
                                 valuesAWMS  = list(c(0.10),
                                                    c(0.30),
                                                    c(0.50)),
                                 typeAWMS    = c("target"),
                                 out)

  out <- toolAWMSScenarioTargets(name        = "ssp5",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2050", "y2100"),
                                 targetAWMS  = c("digester", "lagoon"),
                                 valuesAWMS  = list(c(0.10, 1.25),
                                                    c(0.35, 1.50),
                                                    c(0.70, 2.00)),
                                 typeAWMS    = c("target", "relative_change"),
                                 out)

  # nolint start
  return(list(x           = out,
              weight      = manureExcreted,
              unit        = "share",
              description = paste("Share of excreted nitrogen within stables excreted in different animal waste management systems"),
              min         = 0,
              max         = 1))
  # nolint end
}
