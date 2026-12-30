# Finite intravenous infusions given as one dose over a fixed number of
# minutes: "mg over 30 min" and "mg/kg over 30 min" (finiteInfusionBaseUnits in
# R/constants.R), and their scheduled forms "mg over 30 min qd|bid|tid".  The
# aminoglycosides are always infused, not pushed, and their peak is drawn after
# the infusion ends, so a schedule that targets the peak needs the real
# infusion rather than a bolus (docs/tdm-dose-schedule.md, [decision 9]; Steven
# L. Shafer, 2026-12-24, "Build the scheduled infusion unit").
#
# The engines already simulate an intravenous rate ("mg/hr") held from its row
# until the next rate row, so a finite infusion is a rate on at the dose time
# and a 0 rate DURATION minutes later.  expandFiniteInfusions() rewrites each
# finite-infusion row into that pair before the engine classifies the row, the
# same way expandScheduledDoses(), expandOralPulses() and expandZeroOrderSC()
# rewrite theirs.  The scheduled forms are expanded to their base rows by
# expandScheduledDoses() first, so this only ever meets the base unit.
#
# A per-kilogram infusion ("mg/kg over 30 min") becomes an "mg/kg/hr" rate,
# which the engines scale by the weight as they do any per-kilogram rate; a
# plain "mg over 30 min" becomes "mg/hr".  Overlapping finite infusions of one
# drug are not supported (the rate rows would step rather than add); the
# aminoglycoside intervals (q8h and longer) never overlap a 30-minute infusion.
#
# Mannitol's are in grams: "g over 30 min" and "g/kg over 30 min"
# (finiteInfusionGramUnits), repeated every 8, 6 or 4 hours ("tid", "qid",
# "q4h"), which become "g/hr" and "g/kg/hr" rate pairs (Steven L. Shafer,
# 2026-12-26: "Build both").  Thirty minutes is the label's own (0.25 g/kg
# "as an intravenous infusion over 30 minutes which may be repeated every six
# to eight hours") and Rudehill 1993's.  A finite infusion's 0 row also ends a
# continuous rate of the same drug that was running beside it, since one
# rate is in force at a time: the two are not meant to be mixed.
#
# Two more lengths since 2026-12-30 (FINITE_INFUSION_GRAM_MINUTES), asked for
# by Michael M. Todd when he reviewed the mannitol teaching scenarios for
# Steven L. Shafer: "g over 15 min" and "g/kg over 15 min", the infusion of
# Kaneda 2010, whose senior author he is and whose model this is, also every
# 8, 6 or 4 hours; and "g over 5 min" and "g/kg over 5 min", a bolus, one dose
# only (FINITE_INFUSION_GRAM_REPEATED_MINUTES leaves it out).  The bolus is
# there to teach what a fast infusion does to the plasma osmolality, the
# transient hypotension of Cote 1979 among it; it is not a way to give
# mannitol, and the instantaneous bolus units taken out in October 2026 on his
# advice stay out.  The model was fitted to 15-minute infusions, so a
# 5-minute curve is an extrapolation, which the scenario's page says.  Any
# other length is still entered as a rate and a 0.
#
# A 0 ENDS A DOSE THAT IS BEING GIVEN.  A dose of 0 in a finite-infusion unit
# is a rate of 0 from its own time, so one placed while a dose is running,
# typed or written by the plot's Stop button, ends that dose there (only the
# part given by then is delivered) as well as cancelling the repeats; one
# placed after the dose has finished cancels the repeats alone.  That is the
# mechanism's since 2026-12-24 and is what Stop means for a pump that is
# running; until 2026-12-26 mannitol's help page said the opposite, which
# Devin's review of PR 1448 caught.  A single dose, not repeated, is not
# offered Stop (ongoingAdministration() sees no rate and no schedule): a 0
# typed in its unit while it runs ends it the same way.

# Which units are a finite infusion: "<amount> over <minutes> min", the base
# form only (the scheduled form ends in its frequency, and is turned into the
# base by expandScheduledDoses() before this runs).
isFiniteInfusionUnit <- function(units) {
  grepl(" over [0-9.]+ min$", as.character(units))
}

# The infusion's duration in minutes, read from the unit; NA for a unit that is
# not a finite infusion.
finiteInfusionMinutes <- function(units) {
  units <- as.character(units)
  out <- rep(NA_real_, length(units))
  fin <- isFiniteInfusionUnit(units)
  out[fin] <- as.numeric(sub("^.* over ([0-9.]+) min$", "\\1", units[fin]))
  out
}

# The rate unit a finite infusion delivers at: the unit's own amount, per
# hour ("mg over 30 min" -> "mg/hr", "g/kg over 30 min" -> "g/kg/hr").
finiteInfusionRateUnit <- function(units) {
  sub(" over [0-9.]+ min$", "/hr", as.character(units))
}

# Rewrite each finite-infusion row of one drug's dose table into a rate on at
# its time and a 0 rate `duration` minutes later; other rows are kept.  `dose`
# is Drug/Time/Dose/Units (and any further columns), Time in minutes.  Returns
# the rewritten dose table, ordered by time.
expandFiniteInfusions <- function(dose) {
  if (is.null(dose) || nrow(dose) == 0) return(dose)
  fin <- isFiniteInfusionUnit(dose$Units)
  if (!any(fin)) return(dose)
  keep <- dose[!fin, , drop = FALSE]
  made <- list()
  for (i in which(fin)) {
    row <- dose[i, , drop = FALSE]
    minutes <- finiteInfusionMinutes(row$Units)
    rateUnit <- finiteInfusionRateUnit(row$Units)
    rate <- as.numeric(row$Dose) / (minutes / 60)   # amount over the hours it runs
    on <- row;  on$Units  <- rateUnit; on$Dose  <- rate
    off <- row; off$Units <- rateUnit; off$Dose <- 0; off$Time <- as.numeric(row$Time) + minutes
    made[[length(made) + 1]] <- on
    made[[length(made) + 1]] <- off
  }
  out <- rbind(keep, do.call(rbind, made))
  out <- out[order(as.numeric(out$Time)), , drop = FALSE]
  rownames(out) <- NULL
  out
}
