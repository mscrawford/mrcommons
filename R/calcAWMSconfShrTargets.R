#' @title calcAWMSconfShrTargets
#' @description Share of confined manure nitrogen managed in each animal waste management system (AWMS),
#' with future scenarios built from target shares: absolute targets (for example the digester share) and
#' relative changes (for example the lagoon share) applied to each country's 2010 shares, with the rest
#' distributed in proportion to the 2010 shares. Scenarios: constant, ssp1 to ssp5, transformation,
#' goodpractice.
#' History (up to 2010) and the constant scenario are identical to [calcAWMSconfShr()]; the scenarios after
#' 2010 differ. MAgPIE reads this output as f55_awms_shr_targets.cs4.
#'
#' goodpractice sets the digester share to 0.124, 0.228, 0.352, 0.456, 0.50 and 0.70 in 2030, 2035, 2040,
#' 2045, 2050 and 2100. The 2050 and 2100 values are the digester targets of the former GoodPractice scenario
#' of [calcAWMSconfShr()] (which had 0.15 in 2015 and 0.30 in 2030). The 2030 to 2045 values are an eased path
#' chosen in the Nitrogen-Boundaries project to join the ssp2 state of 2025 without a step: a smoothstep
#' 3s^2 - 2s^3 from 0.08 in 2025 to 0.50 in 2050, then linear to 2100. MAgPIE runs read ssp2 up to 2025
#' (sm_fix_SSP2), so the values this scenario holds for 2015 to 2025 (linear from 2010 to the 2030 state) are not
#' read. Every other system keeps its 2010 proportion of the rest. No literature source is recorded for these
#' targets, here or in [calcAWMSconfShr()].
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

  # Good-practice scenario: a larger digester share, every other system in proportion to 2010.
  # goodpractice: the 2050 and 2100 digester targets (0.50, 0.70) are those of the former GoodPractice
  # scenario of calcAWMSconfShr (which had 0.15 in 2015 and 0.30 in 2030). The 2030 to 2045 targets are an eased
  # path chosen in the Nitrogen-Boundaries project to join the ssp2 state of 2025 (World digester share about
  # 0.08), which MAgPIE runs read up to sm_fix_SSP2 = 2025, without a step: 0.08 + 0.42 * (3s^2 - 2s^3) with
  # s = (year - 2025) / 25, rounded to three decimals. The tool interpolates linearly between target years;
  # 2015 to 2025 hold the linear path from 2010 to the 2030 state, which runs do not read. No literature source
  # is recorded for these targets.
  # GAMS ignores the case of labels: in MAgPIE, goodpractice is the set element GoodPractice, which also
  # names the legacy scenario (f55_awms_shr.cs4); c55_awms_shr_version decides which of the two the model reads.
  # Caveat: this scenario acts through the digester's loss parameters, which are placeholders, not IPCC
  # values. In the IPCC source files read by calcEF3confinement (readSource("IPCC"), folder
  # sources/IPCC), ch10_Frac_LossMS.csv sets the digester's total N loss to 0.10 ("set to 10% due to lack of
  # data") and ch10_Frac_GasMS.csv its volatilisation to 0.05 without comment; IPCC 2006 Vol. 4 Ch. 10
  # (Tables 10.22 and 10.23) has no digester row. The digester's direct N2O factor (0, ch10_awms_conf_ef3.csv)
  # is the IPCC value.
  out <- toolAWMSScenarioTargets(name        = "goodpractice",
                                 startYear   = "y2010",
                                 targetYears = c("y2030", "y2035", "y2040", "y2045", "y2050", "y2100"),
                                 targetAWMS  = c("digester"),
                                 valuesAWMS  = list(c(0.124),
                                                    c(0.228),
                                                    c(0.352),
                                                    c(0.456),
                                                    c(0.50),
                                                    c(0.70)),
                                 typeAWMS    = c("target"),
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
