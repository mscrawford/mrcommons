# First input-data revision that ships the rewritten AWMS scenario set
# (constant, ssp1 to ssp5, transformation). Change here only. The guard below applies
# to callers that state a revision (fullMAGPIE passes rev = rev); callers that leave
# rev at its default (calcManureRecyclingCroplandPast, calcEmisNitrogenAWMSPast) take
# the scenario set as produced.
awmsScenarioSetRevision <- "4.135"

#' @title calcAWMSconfShr
#' @description calculates the share of manure managed in different animal waste management systems in confinements.
#' Starting with IPCC 2005 values, turning into scenarios for the future.
#' @param rev revision number of madrat run. The scenario set produced here (constant, ssp1 to ssp5,
#' transformation) first ships with the input-data revision held in the package constant
#' \code{awmsScenarioSetRevision}; an explicitly given older revision expects the previous set
#' (sdp, a1, a2, b1, b2, GoodPractice), which this version no longer produces, so it is refused with
#' an error. Calls that do not pass \code{rev} are not checked.
#' @return List of magpie objects with results on country level, weight on country level, unit and description.
#' @author Benjamin Leon Bodirsky. Modifications by Edna J. Molina Bacca. Re-written by Michael Crawford.
#' @seealso
#' [calcAWMSconfShrPast()]
#' @examples
#' \dontrun{
#' calcOutput("AWMSconfShr", rev = mrcommons:::awmsScenarioSetRevision)
#' }
#' @importFrom magpiesets findset

calcAWMSconfShr <- function(rev = "0.1") {

  if (!missing(rev) && as.numeric_version(rev) < as.numeric_version(awmsScenarioSetRevision)) {
    stop("calcAWMSconfShr: revision ", as.character(rev), " is older than ", awmsScenarioSetRevision,
         ", the first revision that ships the rewritten AWMS scenario set (constant, ssp1 to ssp5, ",
         "transformation). Older revisions expect the previous set (sdp, a1, a2, b1, b2, GoodPractice), ",
         "which this version of mrcommons no longer produces.")
  }

  # Define historical AWMS confinement shares
  past <- findset("past")
  out <- calcOutput("AWMSconfShrPast", aggregate = FALSE)
  out <- toolHoldConstantBeyondEnd(out)
  out <- add_dimension(out, dim = 3.1, nm = "constant")

  # This calculation will be weighted by the Mt Nr manure excreted
  manureExcreted <- collapseNames(calcOutput("Excretion", aggregate = FALSE)[, past, "confinement"][, , "nr"])
  manureExcreted <- toolHoldConstantBeyondEnd(manureExcreted)

  out <- toolAWMSScenarioCreation(name        = "transformation",
                                  startYear   = "y2010",
                                  targetYears = c("y2030", "y2050", "y2100"),
                                  targetAWMS  = c("digester", "lagoon"),
                                  valuesAWMS  = list(c(0.10, 0.75),
                                                     c(0.35, 0.00),
                                                     c(0.70, 0.00)),
                                  typeAWMS    = c("target", "relative_change"),
                                  out)

  out <- toolAWMSScenarioCreation(name        = "ssp1",
                                  startYear   = "y2010",
                                  targetYears = c("y2030", "y2050", "y2100"),
                                  targetAWMS  = c("digester", "lagoon"),
                                  valuesAWMS  = list(c(0.10, 0.90),
                                                     c(0.30, 0.50),
                                                     c(0.50, 0.00)),
                                  typeAWMS    = c("target", "relative_change"),
                                  out)

  out <- toolAWMSScenarioCreation(name        = "ssp2",
                                  startYear   = "y2010",
                                  targetYears = c("y2030", "y2050", "y2100"),
                                  targetAWMS  = c("digester"),
                                  valuesAWMS  = list(c(0.10),
                                                     c(0.30),
                                                     c(0.50)),
                                  typeAWMS    = c("target"),
                                  out)

  out <- toolAWMSScenarioCreation(name        = "ssp3",
                                  startYear   = "y2010",
                                  targetYears = c("y2030", "y2050", "y2100"),
                                  targetAWMS  = c("lagoon"),
                                  valuesAWMS  = list(c(1.25),
                                                     c(1.50),
                                                     c(2.00)),
                                  typeAWMS    = c("relative_change"),
                                  out)

  out <- toolAWMSScenarioCreation(name        = "ssp4",
                                  startYear   = "y2010",
                                  targetYears = c("y2030", "y2050", "y2100"),
                                  targetAWMS  = c("digester"),
                                  valuesAWMS  = list(c(0.10),
                                                     c(0.30),
                                                     c(0.50)),
                                  typeAWMS    = c("target"),
                                  out)

  out <- toolAWMSScenarioCreation(name        = "ssp5",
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
