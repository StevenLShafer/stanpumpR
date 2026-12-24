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

# The "mg/hr" (or "mg/kg/hr") rate unit a finite infusion delivers at.
finiteInfusionRateUnit <- function(units) {
  ifelse(grepl("^mg/kg ", as.character(units)), "mg/kg/hr", "mg/hr")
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
