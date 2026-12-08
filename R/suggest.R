# Suggest Dosing: work backwards from target effect-site concentrations to a
# dose table.  inst/app-help/models/suggest-algorithm.md describes the method for
# the user; the steps here follow it.
#
#   1. Clean the targets: suggestTargets().
#   2. Lay out the regimen, a bolus at each target time that is not below the
#      one before it and up to two infusion rates in each interval, with every
#      rate change inside the requested window: suggestRegimen().  A falling
#      target gets no bolus and its first rate starts at the target time.
#   3. Seed the doses with ten rounds of proportional correction, reading the
#      effect site at the actual time of the next rate change (or the end).
#   4. Refine with nlm(), minimising the squared effect-site error alone.
#      Both steps read the effect site as a sum of each row's unit-dose curve,
#      simulated once, because the engine is linear in the doses.
#   5. Close the regimen with a single zero-rate row at the end time, so that
#      nothing runs past it.
#
# Only a drug with an effect site and intravenous bolus and infusion units can
# be targeted (suggestSupported()); the dialog offers no others
# (suggestDrugChoices()).

# nlm()'s iteration limit.  Its default of 100 stops a fit of many targets
# short; with the objective a matrix product, 1000 iterations take well under
# a second.
SUGGEST_ITERATION_LIMIT <- 1000L

# What the app says when suggest() returns NULL because suggestTargets() left
# no target (issue #270): before, the dialog closed with nothing done.  A
# clock time earlier than the start is read as the next day, and is dropped
# when that puts it at or after the end time.
SUGGEST_NO_TARGETS_MESSAGE <- paste(
  "Suggest Dosing found no target to work from. Each target needs a",
  "concentration above 0 and a time before the end time; a clock time",
  "earlier than the start of the plot is read as the next day."
)

suggest <- function(
    targetDrug,
    targetTable,
    endTime,
    drugs,
    drugList,
    eventTable,
    referenceTime)
{
  PK <- drugs[[targetDrug]]
  if (!targetDrug %in% drugList || is.null(PK))
    stop(shiny::safeError(paste("Suggest Dosing: unknown drug", targetDrug)))
  if (!suggestSupported(PK))
    stop(shiny::safeError(paste(
      "Suggest Dosing needs a drug with an effect site and intravenous bolus",
      "and infusion units, which", targetDrug, "does not have."
    )))

  cleaned <- suggestTargets(targetTable, endTime, referenceTime)
  if (is.null(cleaned))
  {
    outputComments("Target table is empty")
    return(NULL)
  }
  targets <- cleaned$targets
  endTime <- cleaned$endTime
  outputComments("End Time =", endTime)
  outputComments("Cleaned targets")
  outputComments(targets)

  # Work from the first target, which becomes time 0.  Nothing of this drug is
  # given before it, because the regimen replaces the drug's previous rows.
  offsetTime <- targets$Time[1]
  targets$Time <- targets$Time - offsetTime
  endTime <- endTime - offsetTime
  # The events move with the targets: left where they were, a bypass at 70
  # minutes fell at 70 minutes of the shifted window rather than at 10, and
  # the regimen was fitted to the PK before bypass (Carbon's third UI audit,
  # 2026-11-15, H6).  Of the events that change the drug's PK set and fall at
  # or before the window's start, the last is in force at its start.
  events <- eventTable
  if (!is.null(events) && nrow(events) > 0) {
    events$Time <- as.numeric(events$Time) - offsetTime
    # In time order, ties in the order entered, as simCpCe() applies them;
    # so the one in force at the window's start is the last of those at or
    # before it.  which.max() took the first of two at one time, where the
    # simulation applies the second (Carbon's fourth UI audit, 2026-11-15,
    # M7).
    events <- events[order(events$Time), , drop = FALSE]
    pkEvent <- gsub(" ", "", events$Event) %in% PK$pkEvents
    keep <- pkEvent & events$Time > 0
    before <- which(pkEvent & events$Time <= 0)
    if (length(before) > 0) {
      last <- before[length(before)]
      events$Time[last] <- 0
      keep[last] <- TRUE
    }
    events <- events[keep, , drop = FALSE]
  }

  regimen <- suggestRegimen(targets, endTime, PK)
  outputComments("Structure of the regimen")
  outputComments(regimen)

  # The effect site is read at two sets of times: at each dose's successor,
  # the next later rate change or the end (nextTime, for the proportional
  # correction), and on the grid the fit is judged over (sampleTimes).
  nextTime <- vapply(
    regimen$Time,
    function(t) min(c(regimen$Time[regimen$Time > t], endTime)),
    numeric(1)
  )
  sampleTimes <- seq(0, endTime, length.out = RESOLUTION)
  sampleWeight <- rep(1, length(sampleTimes))
  # A target interval shorter than the grid's spacing can hold no grid point.
  # The target in it then reaches the starting guess but no residual, so the
  # search has no reason to meet it: asked for 3 mcg/mL, 1 at 64 minutes and 3
  # again at 67, with the plot 480 minutes long, the grid steps from 63.03 to
  # 67.88 and the 1 is never scored (Devin's review of pull request 1223).
  # Each missed interval gets one point of its own, at its midpoint, weighted
  # by the share of a grid step it covers, so a brief target is fitted without
  # counting for more than the time it occupies.  Coverage is decided by
  # findInterval(), which is how the objective assigns a target to a time, so
  # an interval is missed here exactly when the objective ignores it.  With
  # nothing missed the grid and the weights are what they always were.
  intervalEnd <- c(targets$Time[-1], endTime)
  missed <- setdiff(seq_len(nrow(targets)),
                    unique(findInterval(sampleTimes, targets$Time)))
  if (length(missed) > 0)
  {
    spacing <- endTime / (RESOLUTION - 1)
    sampleTimes <- c(sampleTimes,
                     (targets$Time[missed] + intervalEnd[missed]) / 2)
    sampleWeight <- c(sampleWeight,
                      pmin(1, (intervalEnd[missed] - targets$Time[missed]) / spacing))
  }
  readTimes <- c(nextTime, sampleTimes)
  simulateCe <- function(Dose)
  {
    DT <- data.frame(Time = regimen$Time, Dose = Dose, Units = regimen$Units)
    wide <- simCpCe(DT, events, PK, endTime, plotRecovery = FALSE)$wide
    stats::approx(wide$Time, wide$"Effect Site", xout = readTimes, rule = 2)$y
  }

  # The kinetics are linear in the doses, so the effect site of any regimen of
  # this shape is the sum of each row's own curve -- that row at a unit dose,
  # every other row at zero -- scaled by the row's dose.  An infusion row's
  # unit rate runs until the next infusion row sets its zero, as its fitted
  # rate will.  Every curve is simulated with all the rows present, so every
  # dose time is on the engine's timeline and the effect site is read there
  # exactly; the grid times are interpolated from that timeline, as the plot
  # is.  One simulation per row, after which every evaluation in the search is
  # a matrix product rather than a simulation.
  rows <- seq_len(nrow(regimen))
  basis <- matrix(
    vapply(rows, function(j) simulateCe(as.numeric(rows == j)), numeric(length(readTimes))),
    ncol = length(rows)
  )
  basisNext   <- basis[seq_along(nextTime), , drop = FALSE]
  basisSample <- basis[length(nextTime) + seq_along(sampleTimes), , drop = FALSE]

  targetAt <- function(times) targets$Target[findInterval(times, targets$Time)]

  # Proportional correction.  Each dose is scaled by the ratio of the target in
  # force at its time to the effect site at its successor: a bolus is judged
  # where the infusion takes over, an infusion where the next rate replaces
  # it.  A dose whose effect site reads zero there is left alone rather than
  # divided by zero.
  seedTarget <- targetAt(regimen$Time)
  for (round in 1:10)
  {
    ce <- drop(basisNext %*% regimen$Dose)
    scale <- is.finite(ce) & ce > 0
    regimen$Dose[scale] <- regimen$Dose[scale] * seedTarget[scale] / ce[scale]
  }

  # Non-linear regression.  The objective is the squared difference between
  # the effect site and the target in force, summed over RESOLUTION evenly
  # spaced times from the first target to the end, plus a point for any target
  # interval those miss: a concentration and nothing else.  Each difference
  # carries the weight of the time it stands for, 1 for a grid point.  It is
  # divided by the total weight and the square of the
  # highest target, which leaves the minimum where it is but makes the
  # objective the same size for every drug and unit, so that nlm()'s stopping
  # rules mean the same thing for each.  typsize puts each dose on the scale
  # of its seed, because a bolus in mg and a rate in mcg/kg/min can differ by
  # orders of magnitude.  A negative dose counts as zero, and the gradient,
  # which the matrix form makes exact, is supplied.
  sampleTarget <- targetAt(sampleTimes)
  scaleTarget <- max(targets$Target)
  weightTotal <- sum(sampleWeight)
  objective <- function(Dose)
  {
    given <- Dose > 0
    error <- (drop(basisSample %*% (Dose * given)) - sampleTarget) / scaleTarget
    value <- sum(sampleWeight * error^2) / weightTotal
    attr(value, "gradient") <-
      2 / weightTotal / scaleTarget *
        drop(crossprod(basisSample, sampleWeight * error)) * given
    value
  }
  seed <- regimen$Dose
  typsize <- ifelse(seed > 0, seed, 1)
  seedObjective <- as.numeric(objective(seed))

  outputComments("About to run nlm")
  fit <- stats::nlm(objective, seed, typsize = typsize, iterlim = SUGGEST_ITERATION_LIMIT)
  fitted <- signif(pmax(fit$estimate, 0), 3)

  # The rounded regimen as the engine itself simulates it, which also checks
  # the sum of curves the search used
  ceFitted <- simulateCe(fitted)[length(nextTime) + seq_along(sampleTimes)]
  fittedObjective <- sum(((ceFitted - sampleTarget) / scaleTarget)^2) / length(sampleTimes)
  outputComments("nlm code", fit$code, "after", fit$iterations, "iterations; objective",
                 seedObjective, "->", fit$minimum, "; rounded and simulated", fittedObjective)

  suggested <- data.frame(
    Time  = regimen$Time + offsetTime,
    Dose  = fitted,
    Units = regimen$Units
  )
  # Close the regimen with one zero-rate row at the requested end.  The engine
  # adds the rates of infusion rows at the same time, so this stops the drug
  # only if no other rate is set there.  suggestRegimen() puts every rate
  # change before the end; this also holds it at the dose table's time
  # precision, where a change within TIME_SNAP_DIGITS of the end would land on
  # it.
  requestedEnd <- cleaned$endTime
  late <- suggested$Units == PK$Infusion.Units &
    round(suggested$Time, TIME_SNAP_DIGITS) >= round(requestedEnd, TIME_SNAP_DIGITS)
  suggested <- rbind(
    suggested[!late, ],
    data.frame(Time = requestedEnd, Dose = 0, Units = PK$Infusion.Units)
  )
  rownames(suggested) <- NULL
  suggested$Drug <- targetDrug
  # The search's diagnostics, for the debug log and the tests: nlm()'s code
  # and iterations, and the objective at the seed, at nlm()'s minimum, and for
  # the rounded regimen as simulated
  attr(suggested, "optimizer") <- list(
    code       = fit$code,
    iterations = fit$iterations,
    seed       = seedObjective,
    minimum    = fit$minimum,
    rounded    = fittedObjective
  )
  suggested
}

# Clean the target table.
#
# Times and targets are parsed as the dose table parses them, and the end time
# and target times are put in minutes from the reference time.  A row is
# dropped when its time is blank, its target is zero or blank, or it is at or
# after the end time; a target at time 0 is kept.  Of several rows at the same
# time the last one entered is kept, as for TCI targets.  The rest are sorted
# and kept as entered, a falling target included: until 2026-12-07 a target
# lower than the one before was raised to it by cummax(), silently, so a
# request for 3 then 2.5 mcg/mL held 3 for the whole second interval while the
# fit reported that it had converged (found while writing the Miller chapter's
# paragraph on what a program can be asked for).  A fall is reached by giving
# less, which is what suggestRegimen() lets the search do.
#
# Returns list(targets = data.frame(Time, Target), endTime), or NULL when no
# target is left.
suggestTargets <- function(targetTable, endTime, referenceTime)
{
  time <- as.character(targetTable$Time)
  # A row with no time is not a target.  Told apart before validateTime(),
  # which turns a blank into "0": dropping the rows whose cleaned time was 0
  # also dropped a target at time 0, and so, once the app passes times in
  # minutes (it does since there are time units), one at the procedure start.
  noTime <- is.na(time) | !nzchar(trimws(time))
  time <- vapply(time, validateTime, character(1), USE.NAMES = FALSE)
  target <- vapply(as.character(targetTable$Target), validateDose, character(1),
                   USE.NAMES = FALSE)
  if (referenceTime == REFERENCE_TIME_NONE)
  {
    time <- suppressWarnings(as.numeric(time))
    endTime <- suppressWarnings(as.numeric(endTime))
  } else {
    time <- clockTimeToDelta(referenceTime, time)
    endTime <- clockTimeToDelta(referenceTime, endTime)
  }
  if (length(endTime) != 1 || !is.finite(endTime)) return(NULL)
  # To the dose table's time precision, so that two times it would show as one
  # are one target
  targets <- data.frame(
    Time   = round(as.numeric(time), TIME_SNAP_DIGITS),
    Target = suppressWarnings(as.numeric(target))
  )
  targets <- targets[
    !noTime & is.finite(targets$Time) & is.finite(targets$Target) &
      targets$Target > 0 & targets$Time < endTime, ]
  targets <- targets[!duplicated(targets$Time, fromLast = TRUE), ]
  if (nrow(targets) == 0) return(NULL)
  targets <- targets[order(targets$Time), ]
  rownames(targets) <- NULL
  list(targets = targets, endTime = endTime)
}

# The shape of the regimen, every dose 1.
#
# A bolus at each target time that is not below the one before it.  In the
# interval from each target time to the next (or to the end time), an infusion
# from the target time plus tPeak and a second rate a fifth of the way from
# there to the end of the interval, both in whole minutes from the first
# target.  A rate change that would fall at or beyond the end of its interval
# is left out, so every row is inside the requested window and no interval's
# rates overlap the next one's; an interval shorter than tPeak gets the bolus
# alone.  The closing zero-rate row is added by suggest() after the fit,
# because it is not a free parameter.
#
# A FALLING target is reached by giving less, so its interval differs in two
# ways (2026-12-07).  It gets no bolus, because a bolus can only raise the
# concentration: the search set one to zero anyway and left a 0-mg row in the
# dose table.  And its first rate starts AT the target time rather than tPeak
# later, because the previous interval's higher rate runs on until the next
# rate row replaces it; tPeak's purpose is to let a bolus reach its peak
# before the infusion takes over, which is a step up's problem and not a step
# down's.  The search then holds that first rate low while the concentration
# falls -- as low as the fall needs, which for a large one is zero -- and sets
# the second to hold the new target, which is what a clinician writes: turn it
# down, wait, then hold.
suggestRegimen <- function(targets, endTime, PK)
{
  intervalEnd <- c(targets$Time[-1], endTime)
  falling <- c(FALSE, diff(targets$Target) < 0)
  bolusTimes <- numeric(0)
  infusionTimes <- numeric(0)
  for (i in seq_len(nrow(targets)))
  {
    start <- targets$Time[i]
    if (!falling[i]) bolusTimes <- c(bolusTimes, start)
    first <- if (falling[i]) start else max(start, round(start + PK$tPeak))
    second <- round(first + (intervalEnd[i] - first) / 5)
    if (first < intervalEnd[i]) infusionTimes <- c(infusionTimes, first)
    if (second > first && second < intervalEnd[i]) infusionTimes <- c(infusionTimes, second)
  }
  regimen <- data.frame(
    Time  = c(bolusTimes, infusionTimes),
    Dose  = 1,
    Units = c(rep(PK$Bolus.Units, length(bolusTimes)),
              rep(PK$Infusion.Units, length(infusionTimes)))
  )
  regimen <- regimen[order(regimen$Time), ]  # stable: a bolus before its infusion
  rownames(regimen) <- NULL
  regimen
}

# Can Suggest Dosing target this drug?  It needs an effect site (a drug without
# one -- the antibiotics, mannitol, the prodrugs codeine and tramadol -- has no
# effect-site concentration to fit) and a bolus unit and an infusion unit that
# are both intravenous, which is what the regimen is made of.  `PK` is the
# drug's entry from getDrugPK().
suggestSupported <- function(PK)
{
  suggestUnitsSupported(PK$Bolus.Units, PK$Infusion.Units) && pkHasEffectSite(PK)
}

suggestUnitsSupported <- function(bolusUnits, infusionUnits)
{
  units <- c(as.character(bolusUnits), as.character(infusionUnits))
  if (length(units) != 2 || any(is.na(units) | !nzchar(units))) return(FALSE)
  # Told apart as simCpCe() tells them apart (isRateUnit(): a rate is per
  # minute, hour or day), not by substring, which reads "mg/kg aminophylline"
  # as a rate because the salt's name contains "min"
  rate <- isRateUnit(units)
  all(doseRoute(units) == ROUTE_IV) && !rate[1] && rate[2]
}

# An effect site in every PK set: ke0 > 0.  A drug without one has ke0 = 0 and
# tPeak = 0, and its effect-site column is NA.
pkHasEffectSite <- function(PK)
{
  length(PK$PK) > 0 &&
    all(vapply(PK$PK, function(set) isTRUE(set$ke0 > 0), logical(1)))
}

# Whether a drug's model has an effect site.  A property of the model, not the
# patient, so it is read once from a reference adult and remembered.
drugHasEffectSite <- memoise::memoise(function(drug)
{
  PK <- tryCatch(
    getDrugPK(drug, weight = 70, height = 170, age = 40, sex = SEX_MALE),
    error = function(e) NULL
  )
  !is.null(PK) && pkHasEffectSite(PK)
})

# The drugs the Suggest Dosing dialog offers, in library order: not a gas, and
# a supported pair of units and an effect site as suggestSupported() requires.
# Both units must be among the drug's own, the ones the dose grid accepts for
# it: atropine and propranolol, given only as boluses, carry an infusion unit
# of mg/hr in the library, and the suggested regimen's infusion rows lost
# their units at the next edit of the grid, which blanks a unit the drug does
# not take (found checking Carbon's second UI audit, 2026-11-15, F7).
suggestDrugChoices <- function(drugDefaults = getDrugDefaultsGlobal())
{
  keep <- vapply(seq_len(nrow(drugDefaults)), function(i)
  {
    drug <- drugDefaults$Drug[i]
    bolus <- as.character(drugDefaults$Bolus.Units[i])
    infusion <- as.character(drugDefaults$Infusion.Units[i])
    !isGasDrug(drug) &&
      suggestUnitsSupported(bolus, infusion) &&
      all(c(bolus, infusion) %in% unlist(drugDefaults$Units[i])) &&
      drugHasEffectSite(drug)
  }, logical(1))
  drugDefaults$Drug[keep]
}
