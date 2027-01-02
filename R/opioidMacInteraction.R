# -----------------------------------------------------------------------------
# Opioid reduction of MAC
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Fable 5.1), 2026-10-05, at the request of
# Steven L. Shafer.  The model form is from a research summary Shafer
# commissioned from Gemini ("Pharmacodynamic Modeling of
# Opioid-Induced Reduction in Minimum Alveolar Concentration: A MEAC-Normalized
# Mathematical Framework for stanpumpR", supplied 2026-10-05).  Run and verified
# on R 4.6.1 by tests/testthat/test-opioid-mac.R -- which verifies that the code
# does what the equations say, NOT that the parameters are right.
#
# The model
# ---------
# Opioids lower the alveolar concentration needed to prevent movement, steeply
# at first and then to a ceiling: they cannot replace the anaesthetic entirely.
# The opioids in play are put on one scale by dividing each effect-site
# concentration by that opioid's MEAC, and the scaled values are added (Shafer:
# "the algebraic sum of the MEAC(t) of the individual opioids"):
#
#     U(t) = sum_i  Ce_i(t) / MEAC_i
#
# stanpumpR already computes each term -- it is the "% MEAC" series, here as a
# fraction rather than a percentage -- and uses its own MEAC values from
# drugDefaults_global.csv, not the ones tabulated in the Gemini summary.
#
# The fractional reduction in MAC is a sigmoid in U:
#
#     R(U) = Emax * U^gamma / (U50^gamma + U^gamma)
#
# so the MAC in force is MAC0 * (1 - R), and an alveolar concentration that was
# worth M multiples of MAC without opioid is worth
#
#     M / (1 - R(U))
#
# with it.  That is what is plotted: the MAC series RISES when an opioid is on
# board, because the same end-tidal concentration is now a larger multiple of a
# smaller MAC.  Nitrous oxide needs no separate term; it is already summed into
# the MAC series as a fraction of its own MAC, which is the same thing as the
# summary's carrier-gas adjustment.
#
# PARAMETERS: AN APPROXIMATE MODEL
# --------------------------------
# The published studies of opioid MAC reduction do not agree well with one
# another (Shafer, 2026-10-05), and this is offered as an approximate model, not
# a fitted one.  Shafer intends to supply his own parameters; until then the
# values below are a rough fit by Claude to nine published points, adopted at
# his direction on 2026-10-05.
#
# They replace the Gemini summary's "unified default parameter set" (Emax 0.68,
# U50 2.20, gamma 1.75), which did not survive a check against the abstracts of
# the papers it cites (PubMed, 2026-10-05):
#
#   * The concentrations it lists as each study's "EC50" are the concentrations
#     those papers report for a 50% REDUCTION IN MAC.  In this model U50 is where
#     the reduction is half of Emax, which with Emax 0.68 is 34%, not 50%.
#   * Its ceiling of 0.68 is below what the same papers report: remifentanil
#     32 ng/mL reduced isoflurane MAC by 91% (Lang 1996).
#   * Those studies fitted logistic regressions, not Hill curves, so the
#     per-study Emax and slope values in its table do not appear to come from
#     them.
#
# The values here were chosen so that the reduction is about 50% near
# U = 2.2 x MEAC, where the fentanyl and sufentanil studies put it, with a
# ceiling of 0.9.  Observed reduction in MAC, percent, against the two sets,
# using stanpumpR's MEAC values:
#
#   study                 opioid, plasma conc.*     U     observed  these  Gemini
#   McEwan 1993 (cited)   fentanyl      1.67 ng/mL   2.78    50       55     41
#   Katoh 1999            fentanyl      3    ng/mL   5.00    61       67     55
#   Katoh 1999            fentanyl      6    ng/mL  10.00    74       77     64
#   Brunner 1994          sufentanil    0.145 ng/mL  2.59    50       54     39
#   Lang 1996             remifentanil  1.37 ng/mL   1.37    50       39     21
#   Lang 1996             remifentanil 32    ng/mL  32.00    91       85     67
#   Westmoreland 1994     alfentanil   28.8  ng/mL   0.74    50       27      9
#   Sebel 1992            fentanyl      0.78 ng/mL   1.30    59       38     19
#   Sebel 1992            fentanyl      1.72 ng/mL   2.87    67       56     42
#
# * remifentanil (Lang 1996) is arterial WHOLE BLOOD, not plasma (Devin's
#   audit for Charles Minto, 2026-12-09; the card, papers/digests/PMID_8873541.md).
#
# Closer than the set it replaces at every point, and still well short at low
# opioid levels and for alfentanil and remifentanil -- part of which is the MEAC
# each is scaled by rather than the curve.  DOIs: Lang
# 10.1097/00000542-199610000-00006; Katoh 10.1097/00000542-199902000-00012;
# Brunner 10.1093/bja/72.1.42; Westmoreland 10.1213/00000539-199401000-00006;
# Sebel 10.1097/00000542-199201000-00008.
#
# The parameters are isolated here so that they can be replaced without touching
# anything else.
#
# DECIDED (Shafer, 2026-11-25; Gemini's gas-engine audit of 2026-11-23, D-02,
# D-04 and F-02): only the opioids lower MAC here, each on the one MEAC scale
# above, with no potency of its own on MAC.  Dexmedetomidine, the
# benzodiazepines, ketamine and propofol lower MAC too, and the app does not
# show it; inst/app-help/models/opioid-mac.md says so.  A literature search for
# their MAC reductions with sevoflurane (dexmedetomidine, midazolam, ketamine,
# propofol) is recorded as the alternative, not begun.
#
# REVIEW WHEN THE ANAESTHETIC INTERACTION MODEL ARRIVES (Shafer, 2026-11-25):
# he will introduce a large anaesthetic drug interaction model he has been
# developing offline, once the current work has settled.  This file, the
# decision above and the frozen-opioid approximation in
# applyOpioidMacInteraction() (D-03, decided the same day to wait for that
# model) are to be reviewed when it is added.
# -----------------------------------------------------------------------------

OPIOID_MAC_EMAX  <- 0.90   # ceiling on the fractional reduction in MAC
OPIOID_MAC_U50   <- 1.76   # opioid level, in multiples of MEAC, at half of Emax
OPIOID_MAC_GAMMA <- 1.00   # steepness


#' Fractional reduction in MAC produced by opioids
#'
#' @param U total opioid effect-site concentration in multiples of MEAC, summed
#'   over opioids.  Negative or missing values are treated as zero.
#' @param Emax,U50,gamma parameters of the sigmoid; see the file header for
#'   their provenance.  This is an approximate model.
#' @returns the fraction by which MAC is reduced, between 0 and \code{Emax}
#' @export
opioidMacReduction <- function(U, Emax = OPIOID_MAC_EMAX, U50 = OPIOID_MAC_U50,
                               gamma = OPIOID_MAC_GAMMA)
{
  U[is.na(U) | U < 0] <- 0
  Ug <- U^gamma
  Emax * Ug / (U50^gamma + Ug)
}


#' Total opioid effect over time, in multiples of MEAC
#'
#' The sum over every simulated drug of its effect-site concentration divided by
#' its MEAC.  Only the opioids have an MEAC, so only they contribute.  Each
#' drug is read from its own simulated series (\code{derivedEffectSite()}),
#' which is dense where its curve bends, as the MEAC and Interaction panels
#' read it (R/derivedSeries.R).  Until 2026-11-24 it was read from the drug's
#' 100 equispaced points, which on a 24-hour plot are 14.5 minutes apart: a
#' remifentanil bolus at 5 minutes read 0.64 x MEAC at 6.2 minutes where its
#' effect site was at 7.8 ng/mL, and its effect began before it was given, on
#' a plot of any length (Gemini's gas-engine audit of 2026-11-23, D-01).
#'
#' @param drugs the intravenous entries of the \code{drugs} list, each with its
#'   \code{results} (long form, with an "Effect Site" series) and \code{MEAC}.
#'   An entry with no \code{results} is read from its \code{equiSpace}
#'   \code{MEAC} column, a percentage of MEAC, as \code{simCpCe()} writes it.
#' @param times the times to evaluate at; by default the drugs' own simulated
#'   times together with the equispaced grid (\code{derivedSeriesTimes()})
#' @returns a data frame of \code{Time} and \code{U}, or NULL if no drug with an
#'   MEAC has been simulated
#' @export
totalOpioidMEAC <- function(drugs, times = NULL)
{
  meac <- function(d) {
    m <- suppressWarnings(as.numeric(d$MEAC))
    if (length(m) == 1 && !is.na(m) && m > 0) m else 0
  }
  fromSeries <- function(d) !is.null(d$results) && meac(d) > 0
  fromGrid <- function(d) is.null(d$results) && !is.null(d$equiSpace$MEAC) &&
    any(d$equiSpace$MEAC > 0, na.rm = TRUE)
  # A companion entry (the Minto model drawn beside the library's
  # remifentanil; R/alternativeModels.R) is a second line of the same drug,
  # not a second opioid, so it is left out of the sum.
  opioids <- Filter(function(d) is.list(d) && !isAlternativeModelEntry(d) &&
                      (fromSeries(d) || fromGrid(d)), drugs)
  if (length(opioids) == 0) return(NULL)

  if (is.null(times)) {
    full <- Filter(fromSeries, opioids)
    times <- if (length(full) == 0) opioids[[1]]$equiSpace$Time else
      derivedSeriesTimes(full, max(unlist(lapply(full, function(d) d$results$Time))))
  }
  U <- Reduce(`+`, lapply(opioids, function(d)
    if (fromSeries(d)) derivedEffectSite(d, times) / meac(d) else
      stats::approx(d$equiSpace$Time, d$equiSpace$MEAC, times, rule = 2)$y / 100))
  data.frame(Time = times, U = U)
}


# The simulated times of the opioids in `drugs` (those read from their own
# series) within `limits`, for applyOpioidMacInteraction()
opioidTimes <- function(drugs, limits)
{
  t <- unlist(lapply(drugs, function(d) {
    if (!is.list(d) || isAlternativeModelEntry(d) || is.null(d$results)) return(NULL)
    m <- suppressWarnings(as.numeric(d$MEAC))
    if (length(m) != 1 || is.na(m) || m <= 0) return(NULL)
    d$results$Time[d$results$Site == "Effect Site"]
  }))
  t <- unique(t)
  t[t > limits[1] & t < limits[2]]
}


#' Apply the opioid interaction to the MAC series
#'
#' Rescales the synthetic "MAC" entry produced by \code{gasDrugEntries()} so
#' that it reports multiples of the opioid-reduced MAC.  The gases themselves
#' are untouched: their concentrations do not depend on the opioid, only what
#' those concentrations are worth.
#'
#' @param gasEntries output of \code{gasDrugEntries()}
#' @param drugs the intravenous entries of the \code{drugs} list
#' @param hypnotic TRUE where an intravenous hypnotic is given at any time the
#'   run reaches (\code{macAwakeHypnoticGiven()}), which silences the
#'   MAC-awake lines and \code{$macAwake} for the whole run.  It is one flag
#'   for the run and not a reading at each time, so a dose at the end
#'   silences the beginning too.
#' @returns \code{gasEntries}, with its "MAC" entry rescaled; unchanged if there
#'   is no MAC entry or no opioid
#' @export
applyOpioidMacInteraction <- function(gasEntries, drugs, hypnotic = FALSE)
{
  mac <- gasEntries[["MAC"]]
  if (is.null(mac)) return(gasEntries)
  series <- mac$results[mac$results$Site == "Plasma", c("Time", "Y")]
  if (is.null(totalOpioidMEAC(drugs, series$Time))) return(gasEntries)
  # The summed brain MAC, the panel's effect-site line (gasBrainMac()), at the
  # same times; the opioid reduces the MAC it is a multiple of in the same way
  brain <- mac$results[mac$results$Site == "Effect Site", c("Time", "Y")]
  if (!identical(brain$Time, series$Time)) brain <- series

  # Time until threshold, if it is being shown.  The opioid-adjusted MAC is the
  # unadjusted MAC divided by (1 - R), so it falls to the threshold when the
  # unadjusted MAC falls to threshold * (1 - R).
  #
  # APPROXIMATION: R is held at its value at the moment delivery stops, though
  # the opioid's effect-site concentration goes on changing.  The error has no
  # fixed direction: where the opioid is waning the adjusted MAC falls FASTER
  # than this says and the time reads long, and where its effect-site
  # concentration is still rising (a bolus just given) it falls slower and the
  # time reads short, as inst/app-help/models/opioid-mac.md says.  Until
  # 2026-11-23 this comment said it always erred long (ChatGPT's gas-engine
  # audit of 2026-11-23, D-01).  Doing it properly would follow each opioid's
  # own washout after delivery stops, which the intravenous engines keep as
  # recoveryStatesOwn (effect-site amplitudes and rates, advanceStatesOnto())
  # when the time until threshold is drawn, but not for every engine (not the
  # Michaelis-Menten or transit-chain engines, nor through a pending lag),
  # and the coupled gas washout would need a threshold that changes with the
  # time since the stop: a proposal recorded in
  # docs/gas-engine-audit/gemini-2026-11-23-assessment.md (D-03).  Until
  # 2026-11-24 this comment said the engines did not expose them.  DECIDED
  # (Shafer, 2026-11-25): left as it is for the anaesthetic drug interaction
  # model he will introduce (see the file header).  How large it is, measured
  # that day: remifentanil 0.2 mcg/kg/min with 2% sevoflurane for 60 minutes,
  # both stopped, threshold 0.1 MAC, reads 24.6 minutes where the time with
  # remifentanil washing out alongside is 22.5 (about 9% long).
  #
  # MEASURED AGAIN on 2027-01-02, when the time moved from the end-tidal MAC
  # to the vessel-rich group's (macRecoveryTime()), and it is not 9% now.
  # The same case (70 kg, 170 cm, 40 years, a man; 2% sevoflurane in 2 L/min
  # of oxygen at a ventilation of 4 L/min set) reads 64.2 minutes where the
  # time with remifentanil washing out alongside is 14.2; on the end-tidal
  # MAC, as it was read until that day, 44.7 where it is 10.7.  At that rate
  # the effect site is 5.4 times the MEAC and R is 0.68, so the threshold held
  # is 0.032 MAC of the agent alone, which the brain takes an hour to reach,
  # while the remifentanil itself is gone in minutes.  What was different on
  # 2026-11-25 is not recorded, and the 24.6 and 22.5 could not be
  # reproduced.  The help page gives the new figures, and
  # tests/testthat/test-opioid-mac.R holds them to the model.
  # [decision] for Dr Shafer: the decision of 2026-11-25 was taken on an error
  # of 9%; whether the held R stands at this size, ahead of his interaction
  # model, is his to say.
  #
  # The opioid's own times inside the plot join the MAC series, so a bolus's
  # peak effect is drawn where it is, not only at the gas engine's points
  # (2.4 minutes apart late in a 24-hour plot); the unadjusted MAC, a smooth
  # curve, is interpolated there.  The time until threshold is COMPUTED there,
  # not interpolated: it jumps at a bolus (from 13 to 200 minutes for 140 mcg
  # of remifentanil under 2% sevoflurane), so read between the gas points it
  # was 150 minutes at the bolus's peak where it is 206 (CodeRabbit on PR
  # #864).  Each added time washes out from the state interpolated between
  # the gas points either side (gasWashoutWithTimes()), with the threshold the
  # opioid sets at that time, and gasCoupledRecovery() computes the rows where
  # that threshold moves rather than a sample of them.  A washout made with
  # rebreathing (gasWashout(rebreathing = TRUE), which nothing in the app or
  # the APIs passes here) is read row by row off its own sums of exponentials,
  # which an added row does not have, so there the opioid's times are left out
  # of the series as well, and the curve and its time until threshold stay at
  # the gas engine's points.
  extra <- setdiff(opioidTimes(drugs, range(series$Time)), series$Time)
  aug <- if (!is.null(mac$washout) && identical(mac$washout$Time, series$Time))
    gasWashoutWithTimes(mac$washout, extra)
  if (!is.null(mac$washout) && is.null(aug)) extra <- numeric(0)
  if (!is.null(aug)) extra <- aug$extra
  if (length(extra) > 0) {
    o <- order(c(series$Time, extra))
    brain <- data.frame(Time = c(brain$Time, extra),
                        Y = c(brain$Y, seriesStepAt(brain$Time, brain$Y, extra)))[o, , drop = FALSE]
    series <- data.frame(Time = c(series$Time, extra),
                         Y = c(series$Y, seriesStepAt(series$Time, series$Y, extra)))[o, , drop = FALSE]
    rownames(series) <- NULL
    rownames(brain) <- NULL
  }
  R <- opioidMacReduction(totalOpioidMEAC(drugs, series$Time)$U)
  recovery <- NULL
  if (!is.null(mac$washout)) {
    w <- if (!is.null(aug)) aug$washout else mac$washout
    recovery <- macRecoveryTime(w, mac$age, mac$endCe * (1 - R))
  }
  unadjusted <- brain
  series$Y <- series$Y / (1 - R)
  brain$Y <- brain$Y / (1 - R)

  # Rebuilt through gasEntry() so that the normalisation series, the equispaced
  # values behind the hover readout, and the maxima all follow.
  gasEntries[["MAC"]] <- gasEntry(
    drug         = "MAC",
    alveolar     = series,
    brain        = brain,
    xout         = mac$equiSpace$Time,
    drugDefaults = NULL,
    # keeping the temperature's adjustment of a cooled run (gasDrugEntries();
    # CodeRabbit on PR 1251)
    unitLabel    = if (isTRUE(grepl("temperature", mac$unitLabel)))
      "opioid- and temperature-adjusted" else "opioid-adjusted",
    typical      = c(lower = mac$lowerTypical, typical = mac$typical,
                     upper = mac$upperTypical),
    color        = mac$Color,
    recovery     = recovery,
    endCe        = mac$endCe
  )
  gasEntries[["MAC"]]$washout <- mac$washout
  gasEntries[["MAC"]]$age     <- mac$age
  # what the panel's effect-site line is called (gasEffectSiteName())
  gasEntries[["MAC"]]$effectSiteName <- mac$effectSiteName
  # The agent alone and MAC-awake beside it (macAwakeRisk()), unless an
  # intravenous hypnotic is given, which covers awareness itself, and only
  # where an opioid lowers MAC at all: one in the table at 0 leaves the
  # opioid-adjusted MAC the agent's own (Devin on PR 1225)
  if (!isTRUE(hypnotic) && any(R > 0)) {
    gasEntries[["MAC"]]$macAwake <- data.frame(Time = unadjusted$Time, unadjusted = unadjusted$Y,
                                               adjusted = brain$Y)
    gasEntries[["MAC"]]$results <- rbind(
      gasEntries[["MAC"]]$results,
      data.frame(Drug = "MAC", Time = unadjusted$Time, Site = MAC_AWAKE_SITES[["agent"]],
                 Y = unadjusted$Y, stringsAsFactors = FALSE)[, names(gasEntries[["MAC"]]$results)],
      data.frame(Drug = "MAC", Time = unadjusted$Time, Site = MAC_AWAKE_SITES[["awake"]],
                 Y = MAC_AWAKE_WARNING, stringsAsFactors = FALSE)[, names(gasEntries[["MAC"]]$results)])
  }
  gasEntries
}

# -----------------------------------------------------------------------------
# The MAC-awake warning (Steven L. Shafer, 2026-12-07, after Richard Epstein's
# review: "MAC measures movement, not awareness; high remifentanil could drop
# the volatile below MAC-awake").  With the opioid-MAC interaction on, the MAC
# panel is the opioid-adjusted MAC, which may read 1 or more (no movement)
# while the agent itself is well below what keeps a patient unaware.  So the
# panel also draws the agent alone (the summed brain MAC without the opioid,
# dotted) and MAC-awake (dashed), and the app warns from the first time the
# opioid-adjusted MAC is at least 1 while the agent alone is below MAC-awake.
# Shafer's three decisions of 2026-12-07, on Claude's recommendations: the
# threshold is 0.5 MAC (MAC-awake is about 0.33 MAC for the volatile agents;
# 0.5 is Epstein's, with a margin, since this is a warning); opioids do not
# lower it (they lower MAC-awake far less than MAC: Katoh, Uchiyama and
# Ikeda 1994, Br J Anaesth 73:322, PMID 7946857, read in the abstract,
# sevoflurane's MAC-awake 0.36 MAC without fentanyl and 0.30 MAC at 2 ng/mL;
# so holding it fixed errs toward warning); and nothing is said or drawn
# while an intravenous hypnotic is given, which covers awareness itself.
# -----------------------------------------------------------------------------

#' MAC-awake for the warning, MAC equivalents of the agents alone
#' @keywords internal
MAC_AWAKE_WARNING <- 0.5

#' The MAC panel's two lines for the warning, as the legend names them
#' @keywords internal
MAC_AWAKE_SITES <- c(agent = "Agent alone (no opioid)", awake = "MAC-awake")

#' The intravenous hypnotics whose dose silences the MAC-awake warning
#' @keywords internal
MAC_AWAKE_HYPNOTICS <- c("propofol", "ciprofol", "etomidate", "ketamine", "esketamine",
                         "dexmedetomidine", "midazolam", "remimazolam")

#' The first time the opioid keeps the patient from moving while the agent
#' alone is below MAC-awake
#' @param mac the MAC entry, after applyOpioidMacInteraction()
#' @returns minutes, or NULL
#' @keywords internal
macAwakeRisk <- function(mac)
{
  i <- macAwakeRiskRow(mac)
  if (is.null(i)) NULL else mac$macAwake$Time[[i]]
}

#' The row of macAwakeRisk(): at a physiology step two rows share one time,
#' and the message quotes the row that met the criteria, not the first at
#' that time (Devin on PR 1225)
#' @param mac the MAC entry, after applyOpioidMacInteraction()
#' @returns a row of \code{mac$macAwake}, or NULL
#' @keywords internal
macAwakeRiskRow <- function(mac)
{
  w <- mac$macAwake
  if (is.null(w) || !nrow(w)) return(NULL)
  at <- which(w$adjusted >= 1 & w$unadjusted < MAC_AWAKE_WARNING)
  if (!length(at)) NULL else at[[1]]
}

#' Whether an intravenous hypnotic is given within the run
#'
#' Only an intravenous dose above 0 at a time the run reaches counts: nasal
#' esketamine is not an intravenous hypnotic, and a dose after the hypoxia
#' stop is never given (Devin on PR 1225).
#' @param DT the dose table, times in minutes (doseTableClean())
#' @param maximum the end of the run, minutes (simulationMaximum())
#' @returns TRUE or FALSE
#' @keywords internal
macAwakeHypnoticGiven <- function(DT, maximum = Inf)
{
  if (is.null(DT) || !nrow(DT)) return(FALSE)
  drug <- as.character(DT$Drug)
  dose <- suppressWarnings(as.numeric(DT$Dose))
  time <- suppressWarnings(as.numeric(DT$Time))
  # Several TCI targets of one drug at one time: the controller keeps the
  # last entered (tciSchedule()), so an earlier target it discards gives no
  # drug (CodeRabbit on PR 1225: a target of 3 then 0 at one time delivers
  # nothing).
  target <- as.character(DT$Units) %in% tciUnits
  overridden <- rep(FALSE, nrow(DT))
  overridden[target] <- duplicated(data.frame(drug, time)[target, ], fromLast = TRUE)
  any(drug %in% MAC_AWAKE_HYPNOTICS & !is.na(dose) & dose > 0 & !overridden &
        doseRoute(DT$Units) == ROUTE_IV & !is.na(time) & time < maximum)
}

#' What the app says of it
#' @param time the time as the plot shows it
#' @param agent the agent alone then, MAC
#' @keywords internal
macAwakeMessage <- function(time, agent)
  paste0("Possible awareness from ", time, ": the opioid keeps the patient from moving ",
         "(opioid-adjusted MAC 1 or more), but the agent alone is at ", format(signif(agent, 2)),
         " MAC, below MAC-awake (", MAC_AWAKE_WARNING, " MAC). MAC measures movement, not ",
         "awareness, and opioids do little for awareness.")
