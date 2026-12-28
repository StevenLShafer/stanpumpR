
#' Turn a simulated plasma and effect-site series into the shapes the app plots
#'
#' Splits out of \code{simCpCe()} so that a drug whose series changes after it
#' was first simulated -- because it received a contribution from a parent
#' drug's active metabolite -- can be finished the same way, rather than having
#' the normalisation, the equispaced grid and the maxima recomputed by hand in
#' two places.
#'
#' @param wide a data frame of \code{Time}, \code{Plasma}, \code{Effect Site}
#'   and \code{Recovery}
#' @param PK PK parameters from \code{getDrugPK(drug)}
#' @param maximum maximum length of simulation in minutes
#' @param plotRecovery should recovery be kept in the plotted series?
#'
#' @returns a list of \code{results}, \code{equiSpace} and \code{max}
#' @keywords internal
finishDrugSeries <- function(wide, PK, maximum, plotRecovery)
{
  results <- wide
  maxCp <- max(results$Plasma)

  # A pure prodrug -- codeine, tramadol -- has no effect site of its own, so
  # its effect-site column is NA at every point.  That is right for the plotted
  # series, because simulationPlot() drops NA rows and the drug is then drawn
  # as plasma only.  It is not right for anything derived, which is why every
  # scalar below is guarded: max() would return NA and approx() would refuse to
  # interpolate a column with fewer than two non-NA values.
  ceAllNA <- all(is.na(results$"Effect Site"))
  maxCe <- if (ceAllNA) 0 else max(results$"Effect Site", na.rm = TRUE)

  # An osmotic agent's plasma column is serum osmolality, baseline included.
  # Normalised to its peak that would read about 95% before any dose, so the
  # rise above the baseline is normalised instead.  The absolute values, which
  # the unnormalised plot shows, are left alone.
  plasmaRise <- results$Plasma
  if (!is.null(PK$osmotic)) plasmaRise <- plasmaRise - PK$osmotic$baseline
  # Likewise the INR (warfarin, R/inr.R), which starts at its drug-free
  # baseline (1 / PCA0 for the turnover model, the fitted baseline for the
  # transit model).
  if (!is.null(PK$inr)) plasmaRise <- plasmaRise - inrBaseline(PK$inr)
  # Likewise the ACT (heparin on bypass, R/act.R), which starts at its baseline
  # clotting time ACT0 before any heparin.
  if (!is.null(PK$act)) plasmaRise <- plasmaRise - actBaseline(PK$act)
  # Likewise a factor concentrate, plotted above the patient's own activity
  # (R/factorBaselines.R).
  if (!is.null(PK$endogenousActivity)) plasmaRise <- plasmaRise - PK$endogenousActivity
  maxRise <- max(plasmaRise)
  results$CpNormCp <- if (maxRise > 0) plasmaRise          / maxRise * 100 else 0
  results$CeNormCp <- if (maxCp > 0) results$"Effect Site" / maxCp * 100 else 0
  # A drug with NO effect site has nothing to normalise to its peak, and 0 is
  # not the honest answer: 0% of a peak that does not exist reads as a real
  # measurement.  It was invisible while the normalisation blanked the line
  # for such a drug, and became a flat zero curve once the series a
  # normalisation is about was drawn whatever the line type (Devin's review of
  # PR 1269, reproduced on the mepivacaine scenario: its effect site is NA at
  # every point, and both of these came back as 37 rows of 0).  NA is what the
  # effect-site column itself holds and what CeNormCp already gives, and
  # simulationPlot() drops NA rows.  An effect site that EXISTS and is zero
  # everywhere -- a dose of 0 -- still reads 0, since there the zero is real.
  results$CpNormCe <- if (maxCe > 0) results$Plasma        / maxCe * 100 else if (ceAllNA) NA_real_ else 0
  results$CeNormCe <- if (maxCe > 0) results$"Effect Site" / maxCe * 100 else if (ceAllNA) NA_real_ else 0

  # Calculate equispaced output
  xout <- equispaceTimes(maximum)
  equiSpaceCe <- if (ceAllNA) {
    # Zero, not NA.  A prodrug has no effect of its own and its MEAC is zero,
    # and the hover readout reads equiSpace.  (The total-opioid MEAC sum did
    # too until 2026-11-24; it reads each drug's own series now,
    # totalOpioidMEAC().)  The metabolite's row is where the effect actually
    # appears.
    rep(0, length(xout))
  } else if (sum(!is.na(results$"Effect Site")) < 2) {
    # a plot of length 0 has one time point, which approx() refuses (the
    # exported simCpCe() stopped at maximum = 0)
    rep(results$"Effect Site"[1], length(xout))
  } else {
    stats::approx(x = results$Time, y = results$"Effect Site", xout = xout)$y
  }
  # Recovery is missing wherever it could not be computed -- a dose given that
  # has not begun to be absorbed; see pendingDoseTimes().  na.rm = FALSE so
  # that such a stretch stays missing instead of being interpolated across,
  # which would invent a number for exactly the interval that has none.  It
  # costs up to one grid step of extra blank at each end of the stretch, the
  # bracketing interval being partly unknown, and erring blank is the right way
  # round.  approx() refuses a column with fewer than two known values, so the
  # all-missing case -- a dose that never starts within the run -- is handled
  # before it gets there.
  equiSpaceRecovery <- if (sum(!is.na(results$Recovery)) < 2) {
    rep(NA_real_, length(xout))
  } else {
    stats::approx(x = results$Time, y = results$Recovery, xout = xout,
                  na.rm = FALSE)$y
  }
  equiSpace <- data.frame(
    Drug = PK$drug,
    Time = xout,
    Ce = equiSpaceCe,
    Recovery = equiSpaceRecovery
  )

  equiSpace$Ce[1] <- 0  # Approx tends to make it a very small negative number
  # No MEAC: zero, or missing (a library row edited blank)
  if (!isTRUE(PK$MEAC > 0))
  {
    equiSpace$MEAC <- 0
  } else {
    equiSpace$MEAC <- equiSpace$Ce / PK$MEAC * 100
  }
  # na.rm, for the same reason, and -Inf rather than a maximum if every point
  # is missing.  The plot reads this to scale the recovery axis and treats zero
  # as "no axis to draw", which is what an all-missing column should give.
  maxRecovery <- suppressWarnings(max(results$Recovery, na.rm = TRUE))
  if (!is.finite(maxRecovery)) maxRecovery <- 0
  max <- data.frame(
    Drug = PK$drug,
    Recovery = maxRecovery,
    Cp = maxCp,
    Ce = maxCe
  )
  if (!plotRecovery) results$Recovery <- NULL
  results <- stackSeries(results)
  results$Drug <- PK$drug
  results <- results[, c(4, 1, 2, 3)]
  # Structure of results
  # Four columns: Drug, Time, Site, Y
  # 7 Sites: Plasma, Effect Site, CpNormCp, CeNormCp, CpNormCE, CeNormCe, and MEAC
  # These will be subset in simulation plot as needed.

  list(
    results = results,
    equiSpace = equiSpace,
    max = max
  )
}


#' Stack a drug's series, one row per time and site
#'
#' What \code{tidyr::gather(wide, "Site", "Y", -Time)} returned, and exactly
#' that: the columns \code{Time}, \code{Site} and \code{Y}, the sites stacked
#' in the order of their columns and each site's rows in the order they came
#' in, \code{Site} as character, a plain data frame with automatic row names.
#' \code{test-stack-series.R} holds the two to \code{identical()} on the
#' frames the simulations really pass.
#'
#' It replaced that call on 2026-12-28 because the call is on every
#' simulation's path and cost far more than the simulation's own arithmetic
#' wherever simulations are repeated by the hundred (the probability of target
#' attainment, the Bayesian search, Suggest a schedule): about 2 ms a call
#' from a script and 7 to 9 ms under Shiny, against 0.015 ms for this.  Its
#' column selection (tidyselect) walks the call stack, so its cost grew with
#' the stack's depth, and a reactive that draws the plot is some three hundred
#' frames down: \code{sys.calls()} and \code{sys.frames()} alone were a
#' quarter of a profile of the app's target-attainment run.  This looks at no
#' stack.  The measurements are in R/targetAttainment.R, \emph{WHAT IT COSTS}.
#'
#' The columns are taken as plain vectors, which is what every engine and
#' \code{mergeMetaboliteSeries()} return: \code{gather()} also carried a
#' class or other attributes of the \code{Time} column and of site columns
#' that shared them, and returned a tibble for a tibble, none of which this
#' does.
#'
#' @param wide a data frame with a \code{Time} column and one column per site
#'
#' @returns a data frame of \code{Time}, \code{Site} and \code{Y}
#' @keywords internal
stackSeries <- function(wide)
{
  # as a plain list: `[[` on a data frame dispatches, and costs more than the
  # whole of the rest
  columns <- unclass(wide)
  time <- columns[["Time"]]
  sites <- names(columns)[names(columns) != "Time"]
  if (is.null(time) || length(sites) == 0)
    stop("stackSeries() needs a Time column and at least one site.")
  n <- length(time)
  out <- list(
    Time = rep(time, times = length(sites)),
    Site = rep(sites, each = n),
    Y    = unlist(columns[sites], use.names = FALSE)
  )
  attr(out, "row.names") <- .set_row_names(n * length(sites))
  class(out) <- "data.frame"
  out
}


#' Cut an engine's output at the end of the window
#'
#' Drops the rows after \code{maximum} from an engine's wide output, and the
#' same times from the effect-site state sets it carries as attributes
#' (\code{recoveryStates}, \code{metaboliteRecoveryStates}).  Every engine's
#' time line has a point at \code{maximum} itself, so the cut series still
#' ends there.
#'
#' @param results an engine's output: a data frame with a \code{Time} column
#' @param maximum end of the window, minutes
#'
#' @returns \code{results}, unchanged when nothing lies after \code{maximum}
#' @keywords internal
clipToWindow <- function(results, maximum)
{
  keep <- results$Time <= maximum
  if (all(keep)) return(results)
  sets <- c("recoveryStates", "metaboliteRecoveryStates")
  states <- lapply(sets, function(a) clipStateSet(attr(results, a), maximum))
  results <- results[keep, , drop = FALSE]
  rownames(results) <- NULL
  for (i in seq_along(sets)) attr(results, sets[i]) <- states[[i]]
  results
}

#' Cut a state set from \code{recoveryStateSet()} at the end of the window
#'
#' @param set a state set, or NULL
#' @param maximum end of the window, minutes
#'
#' @returns the set without its times after \code{maximum}
#' @keywords internal
clipStateSet <- function(set, maximum)
{
  if (is.null(set)) return(set)
  keep <- set$time <= maximum
  if (all(keep)) return(set)
  set$time  <- set$time[keep]
  set$state <- set$state[keep, , drop = FALSE]
  if (is.matrix(set$lambda)) set$lambda <- set$lambda[keep, , drop = FALSE]
  if (!is.null(set$pending)) {
    set$pending <- set$pending[keep]
    # as recoveryStateSet() does: nothing pending is no mask
    if (!any(set$pending)) set$pending <- NULL
  }
  set
}


#' Add engine results run on the same time line
#'
#' Each part is one engine's output for some of a drug's doses, all on the
#' same time line.  The concentrations add; the time until threshold does not,
#' and is solved again from the summed effect-site states.
#'
#' @param parts a list of engine outputs (\code{Time}, \code{Cp}, \code{Ce},
#'   \code{Recovery}), the first being the run that carries every
#'   non-oral dose
#' @param plotRecovery was recovery asked for?  The parts then carry their
#'   \code{recoveryStates}.
#' @param emerge the threshold, in the units the engines simulate
#'
#' @returns one engine output, the sum of the parts
#' @keywords internal
superposeEngineResults <- function(parts, plotRecovery, emerge)
{
  out <- parts[[1]]
  for (part in parts[-1])
  {
    if (!identical(part$Time, out$Time))
      stop("Cannot add engine runs on different time lines.")
    for (col in setdiff(names(out), c("Time", "Recovery")))
      out[[col]] <- out[[col]] + part[[col]]
  }
  if (plotRecovery)
  {
    states <- mergeStateSets(out$Time, lapply(parts, attr, "recoveryStates"))
    out$Recovery <- recoveryFromStates(states, emerge)
    attr(out, "recoveryStates") <- states
  }
  out
}


#' Simulate plasma and effect site concentration from time 0 to maximum
#'
#' See \code{vignette("stanpumpR-single-PK", package = "stanpumpR")} for an example
#'
#' The result covers the window from 0 to \code{maximum}, and only that: a
#' dose AFTER \code{maximum} is not simulated (it cannot change the
#' curves inside the window), a dose AT \code{maximum} is -- it is given at
#' that instant, and the value there is the one after it, as at time 0 --
#' and the returned series, the maxima in
#' \code{max} and the normalised series (CpNormCp and the rest, scaled to those
#' maxima) all stop at \code{maximum}.  A dose given before \code{maximum} is
#' simulated in full, including an oral dose whose absorption starts after it.
#' The app chooses \code{maximum} long enough to take in every dose before it
#' calls this.
#'
#' @param dose table of individual doses
#' @param events table of events
#' @param PK PK parameters from \code{getDrugPK(drug)}
#' @param maximum end of the simulation, in minutes: the window is 0 to
#'   \code{maximum}, and doses after it are ignored
#' @param plotRecovery should the "time until threshold" be calculated?  For
#'   each time point, how long the effect site would take to fall to
#'   \code{PK$endCe} if all delivery stopped at that moment; returned as the
#'   \code{Recovery} column of \code{equiSpace}.  Checked against stopping
#'   delivery in the simulation itself by
#'   \code{tests/testthat/test-recovery-engines.R} (2026-10-05).
#'
#' @returns a list of data frames with the output of the a single drug
#'   simulation, plus \code{recoveryStates}: the effect-site exponential states
#'   behind the \code{Recovery} column, or NULL when recovery was not asked
#'   for.  A drug that forms an active metabolite additionally carries
#'   \code{metaboliteSeries}, \code{metaboliteName} and
#'   \code{metaboliteRecoveryStates}; \code{foldMetabolites()} adds that
#'   contribution, and its recovery, to the metabolite drug's own row.
#'   \code{tci} holds the TCI schedule, if any, and \code{scheduled} the
#'   repeats of any qd/bid/tid/qid/q4h dose (Drug, Time, Dose, Units), or NULL.
#'   \code{compartments} holds the concentrations in the peripheral volumes
#'   (\code{V2}, \code{V3}) and the amount still in the absorption depots
#'   (\code{Depot}), by \code{Time}, for the compartments the drug has, or
#'   NULL; a drug with an active metabolite also carries
#'   \code{metaboliteCompartments}, the formed metabolite's.  See
#'   \code{R/compartments.R}.
#'
#' @export
simCpCe <- function(dose, events, PK, maximum, plotRecovery)
  {
    # dose <- doseTable
    # pK <- PK
    # maximum <- max

    # The result covers 0 to maximum, however this is called.  A dose at or
    # after maximum cannot change anything inside that window, so it is not
    # simulated: the rule the scheduled repeats and the TCI controller already
    # follow ("no dose is given at or after it").  Simulated, such a dose ran
    # the time line on past maximum, so the returned curves ran on to it and
    # the maxima, and so the normalised curves, were taken from a peak outside
    # the window: 1 mg of propofol at 0 and 100 mg at 120, run to 60, peaked
    # at 1% (audit finding F20, October 2026).  The app lengthens its plot to
    # take in every dose (plotInfo() in R/app_server.R) before calling, so
    # there this matters only when the plot is already its unit's longest,
    # and the app then says the dose falls after the end.
    # STRICTLY after: a dose AT maximum is given.  A bolus produces its peak
    # at the instant it is given, which is why the plot opens at the
    # post-dose value rather than at zero when a drug is given at time 0;
    # the window's other end takes the same convention, or the two ends of
    # one window obey opposite rules (Steven L. Shafer, 2026-12-13: "A dose
    # at Max time should be included in the max calculation.  The rationale
    # is that the first dose for an intravenous drug is given at time 0 ...
    # Even 1 instant later is a lower concentration").  It is the same rule
    # on every route: the dose is given and the value drawn is the one after
    # it, which for an oral dose is unchanged, nothing having been absorbed
    # yet.  F20 is not reopened by this: a dose at maximum adds no knot past
    # maximum, so no peak outside the window can reach the maxima.
    late <- suppressWarnings(as.numeric(dose$Time)) > maximum
    late[is.na(late)] <- FALSE
    if (any(late)) dose <- dose[!late, , drop = FALSE]

    # Scheduled doses (qd, bid, tid, qid, q4h): expand each into its repeats out to
    # the end of the plot, while the dose is still in the user's units.  The
    # repeats are also returned on their own, for export; see scheduled.R.
    expanded <- expandScheduledDoses(dose, maximum)
    dose <- expanded$dose

    # A finite infusion ("mg over 30 min", and the base of its scheduled form,
    # which the expansion above has just produced): rewrite each into a rate on
    # at its time and a 0 rate after its duration, which the engines simulate
    # as any intravenous infusion (R/finite-infusion.R, [decision 9]).  The
    # repeats kept for export stay in the "mg over 30 min" unit.
    dose <- expandFiniteInfusions(dose)

    # A dose whose unit names a product other than the plotted drug ("mg
    # aminophylline" for theophylline, "mg PO sulfate" for quinidine) is
    # converted to the plotted drug's mass here, before any expansion that
    # rewrites its unit (a zero-order release writes rate rows with no product
    # word), and the product word is then dropped, so the rest of the
    # pipeline sees the drug itself in an ordinary unit and the conversion is
    # made once.  The drug's `doseProducts` block gives the mass of the
    # plotted drug per mass of each product (doseProductFactor(),
    # R/routes.R); a unit that names no product is the plotted drug.
    if (!is.null(PK$doseProducts) && nrow(dose)) {
      dose$Dose <- dose$Dose * doseProductFactor(dose$Units, PK$doseProducts)
      dose$Units <- stripDoseProduct(dose$Units, names(PK$doseProducts))
    }
    # A potency-defined peptide plotted by mass (oxytocin): doses in units
    # (U, U/hr, mU/min) become micrograms here, by the model's unitPotency,
    # so the U check below, which is for drugs plotted in mcU/mL, never sees
    # them.  See potencyToMass() in R/routes.R.
    if (!is.null(PK$unitPotency) && nrow(dose)) {
      converted <- potencyToMass(dose$Dose, dose$Units, PK$unitPotency)
      dose$Dose <- converted$Dose
      dose$Units <- converted$Units
    }

    # A pulsed extended-release product (Adderall XR): each dose of a
    # formulation the drug lists in oralPulses becomes its pulses, ordinary
    # oral doses at fixed delays; see R/oral-pulses.R.
    dose <- expandOralPulses(dose, PK$oralPulses, maximum)

    # Zero-order oral release (carvedilol): each dose of the default oral form
    # becomes the constant-rate rows that deliver it over the fitted duration,
    # after its lag.  Those rows are rate units with the PO route word, so the
    # classification below makes them an infusion on the drug's apparent oral
    # parameters -- no absorption constant and no bioavailability, both being
    # inside the apparent scale.  See R/oral-zero-order.R.
    dose <- expandOralZeroOrder(dose, PK$oralZeroOrder, maximum)
    releaseWindows <- attr(dose, "releaseWindows")

    # Convert all doses to base units.  mg_Conv/mcg_Conv/ng_Conv are the
    # factors that turn a dose given in that mass unit into the internal
    # amount unit implied by Concentration.Units (amounts in the base unit,
    # volumes in L, so mass/volume stays dimensionally consistent with the
    # plotted concentration unit, e.g. mcg/mL = mg/L): each dose is divided
    # by its matching factor below.
    switch(
      PK$Concentration.Units,  # Units (per ml)
      mcg = {                  # 1 mcg/ml = 1 mg/L
        mg_Conv  <- 1          # 1 mcg/ml = 1 mg / L
        mcg_Conv <- 1000       # 1 mcg/ml = 1,000 mcg / L
        ng_Conv  <- 1000000    # 1 mcg/ml = 1,000 mcg / L = 1,000,000 ng / L
      },
      ng = {                   # 1 ng/ml = 1 mcg/L
        mg_Conv  <- .001       # 1 ng/ml = 0.001 mcg/ml = 0.001 mg/L
        mcg_Conv <- 1        # Native unit
        ng_Conv  <- 1000
      },
      pg = {                   # 1 pg/ml = 1 ng/L: amounts in ng (exenatide)
        mg_Conv  <- 1e-6
        mcg_Conv <- 1e-3
        ng_Conv  <- 1
      },
      mOsm = {                 # An osmotic agent: amounts in mOsm, Cp in mOsm/L
        # 1 mOsm is molecularWeight mg of a solute that does not dissociate,
        # so a dose in mg divided by mg_Conv is a dose in mOsm.
        mg_Conv  <- PK$osmotic$molecularWeight
        mcg_Conv <- PK$osmotic$molecularWeight * 1000
        ng_Conv  <- PK$osmotic$molecularWeight * 1000000
      },
      mmol = {                 # A molar drug: amounts in mmol, Cp in mmol/L
        # molecularWeight is grams of the product as dosed per mole of what
        # is plotted, so a dose in mg divided by it is a dose in mmol.  A
        # drug given as several products (intravenous calcium,
        # R/drugs_calcium.R: "g chloride", "g gluconate") has one weight per
        # product, and each dose takes the weight its unit names.
        mg_Conv  <- molarWeightOfDoses(PK$molar, dose$Units, PK$drug)
        mcg_Conv <- mg_Conv * 1000
        ng_Conv  <- mg_Conv * 1000000
      },
      mcU = {                  # Insulin, vasopressin: amounts in mU, Cp in mU/L = mcU/mL
        # Dosed in units (U) of the preparation, never by mass; the U rows are
        # converted below.
        if (any(grepl("^(g|mg|mcg|ng)( |/|$)", dose$Units)))
          stop("A dose of ", PK$drug, " must be in units (U), not by mass.")
        mg_Conv <- mcg_Conv <- ng_Conv <- NA_real_
      },
      IU = {                   # Activity: amounts in IU, Cp in IU/mL (heparin)
        # 1 IU/mL = 1000 IU/L, so the base amount is 1000 IU and a dose in IU
        # is divided by 1000 below.  Activity has no conversion to a mass, so
        # every mass factor is missing; a mass unit is refused below.
        mg_Conv  <- NA_real_
        mcg_Conv <- NA_real_
        ng_Conv  <- NA_real_
      },
      IUdL = {                 # Activity in IU/dL (= % of normal): a factor concentrate
        # 1 IU/dL = 10 IU/L, so the base amount is 10 IU and a dose in IU is
        # divided by 10 below.  See R/factorBaselines.R.
        mg_Conv  <- NA_real_
        mcg_Conv <- NA_real_
        ng_Conv  <- NA_real_
      },
      mgdL = {                 # Mass in mg/dL: fibrinogen concentrate
        # 1 mg/dL = 10 mg/L, so the base amount is 10 mg and a dose in mg is
        # divided by 10.  See R/factorBaselines.R.
        mg_Conv  <- 10
        mcg_Conv <- 10000
        ng_Conv  <- 10000000
      },
      gL = {                   # Mass in g/L (= mg/mL): serum IgG after immunoglobulin
        # Amounts in g, so a dose in mg is divided by 1000.  See
        # R/factorBaselines.R.
        mg_Conv  <- 1000
        mcg_Conv <- 1e6
        ng_Conv  <- 1e9
      },
      ACT = {                  # Heparin anti-Xa (IU/mL) driving the ACT (R/act.R)
        # The anti-factor Xa activity is simulated exactly as for an "IU" drug
        # (amounts in IU, divided by 1000 below to give IU/mL); actEngineResults()
        # then turns the activity into the activated clotting time.
        mg_Conv  <- NA_real_
        mcg_Conv <- NA_real_
        ng_Conv  <- NA_real_
      },
      INR = {                  # Warfarin: R and S in mg/L, plotted as INR
        # The enantiomer concentrations are simulated in mg/L (= mcg/mL), as
        # for any drug in mcg/mL, and turned into the INR after the engines
        # have run; see inrEngineResults().
        mg_Conv  <- 1
        mcg_Conv <- 1000
        ng_Conv  <- 1000000
      },
      stop("Unsupported Concentration.Units: ", PK$Concentration.Units)
    )
    # Units (insulin, vasopressin): U to mU, so that dividing by litres gives mU/L, which is
    # mcU/mL.  A U dose of a drug reported by mass would have no conversion.
    use <- grep("^U( |/|$)", dose$Units)
    if (length(use) > 0)
    {
      if (!identical(PK$Concentration.Units, "mcU"))
        stop("A dose in units (U) needs a drug reported in mcU/mL; ", PK$drug, " is not.")
      dose$Dose[use] <- dose$Dose[use] * 1000
    }
    # Milliunits are converted only by a drug's unitPotency (potencyToMass(),
    # above), which leaves none behind; any left here have no conversion and
    # would otherwise be read as mass.
    if (any(grepl("^mU( |/|$)", dose$Units)))
      stop(PK$drug, " has no unit potency, so a dose in milliunits (mU) cannot be converted.")
    # A drug dosed in international units takes only those, and only it does.
    # Checked before the mass conversions, which would turn a mass unit on an
    # activity drug into NA silently.
    iuDose <- grepl("^IU( |/|$)", dose$Units)
    if (PK$Concentration.Units %in% c("IU", "ACT", "IUdL")) {
      # An ACT drug (heparin on bypass) is dosed in IU like any activity drug;
      # its anti-Xa activity is simulated the same way before actEngineResults().
      if (!all(iuDose))
        stop(PK$drug, " is dosed in international units (IU), not ",
             paste(unique(dose$Units[!iuDose]), collapse = ", "), ".")
      dose$Dose <- dose$Dose / (if (identical(PK$Concentration.Units, "IUdL")) 10 else 1000)
    } else if (any(iuDose)) {
      stop(PK$drug, " is not dosed in international units (IU).")
    }
    # (A unit naming another product, "mg aminophylline", was converted to
    # the plotted drug's mass after the scheduled expansion above.)
    # One factor per dose row (the molar branch may differ row by row).
    mg_Conv  <- rep_len(mg_Conv,  nrow(dose))
    mcg_Conv <- rep_len(mcg_Conv, nrow(dose))
    ng_Conv  <- rep_len(ng_Conv,  nrow(dose))

    # Grams.  Anchored, because "mg" and every other mass unit contain a "g".
    use <- grep("^g( |/|$)", dose$Units)
    dose$Dose[use] <- dose$Dose[use] * 1000 / mg_Conv[use]
    use <- grep("mg",dose$Units)
    dose$Dose[use] <- dose$Dose[use] / mg_Conv[use]
    use <- grep("mcg",dose$Units)
    dose$Dose[use] <- dose$Dose[use] / mcg_Conv[use]
    use <- grep("ng",dose$Units)
    dose$Dose[use] <- dose$Dose[use] / ng_Conv[use]

    # Convert a dose per kg or per m2 to an absolute dose: per kg by the
    # weight, per m2 by the body surface area (bodySizeDoseFactor(),
    # R/bsa-dosing.R).
    dose$Dose <- dose$Dose * bodySizeDoseFactor(dose$Units, PK$weight, PK$height)

    # Convert dose per hour or per day to dose per minute
    use <- grep("hr",dose$Units)
    dose$Dose[use] <- dose$Dose[use] / 60
    use <- grep("/day", dose$Units)
    dose$Dose[use] <- dose$Dose[use] / MINS_PER_DAY

    # Identify extravascular (PO, SL, IM, IN, SC, RA) and IV bolus doses.  A rate unit
    # (isRateUnit(), R/routes.R) is an input rate whatever its route word, so
    # it is neither: a "mg/day PO" row, the constant-rate oral input of
    # poRateUnits, becomes an infusion row on the drug's apparent oral
    # parameters, with no absorption constant and no bioavailability (the
    # apparent scale already contains F; getDrugPK() sets bioavailability_PO
    # to zero for a drug without ka_PO, so it must not be applied).  Every
    # other unit is classified exactly as before.  (Claude Code, 2026-10-07,
    # at the request of Steven L. Shafer.)
    route <- doseRoute(dose$Units)
    rate  <- isRateUnit(dose$Units)
    dose$PO <- route == ROUTE_PO & !rate
    dose$IM <- route == ROUTE_IM & !rate
    dose$IN <- route == ROUTE_IN & !rate
    dose$SL <- route == ROUTE_SL & !rate
    # A subcutaneous dose shares the tissue depot with RA (R/subcutaneous.R):
    # a drug offers one or the other, so the flags cannot collide.
    dose$RA <- route %in% TISSUE_ROUTES & !rate
    # A continuous perineural infusion ("mg/hr RA", raRateUnits): a rate into
    # the tissue depot, not into the vein.  Only advanceClosedFormPO_IM_IN()
    # carries it; see there.
    dose$RArate <- route %in% TISSUE_ROUTES & rate
    # Set before the slow-depot rows below are added: `route` and `rate` are
    # per row of the table as entered.  Set after, they no longer matched the
    # longer table, so a drug with a slow RA depot given intravenously and by
    # RA in one table stopped with an error, or, when the lengths happened to
    # divide, had its rows mislabelled.  (Claude Code, 2026-10-10.)
    dose$Bolus <- route == ROUTE_IV & !rate
    # A drug infused into the gut (the levodopa intestinal gels; R/enteral.R).
    # Without a transit chain its gut absorption rides on the tissue depot, so
    # its oral doses are tissue doses and its "mg/hr PO" rows a rate into that
    # depot, which advanceClosedFormPO_IM_IN() carries exactly; with one, the
    # rows stay oral and the chain's engine takes the rate into the head of the
    # chain.  No other drug may take the rate.
    enteralRate <- dose$Units %in% enteralRateUnits
    if (any(enteralRate) && !isTRUE(PK$enteralInfusion))
      stop(PK$drug, " is not given by enteral infusion (",
           paste(enteralRateUnits, collapse = ", "), ").")
    if (isTRUE(PK$enteralInfusion) && is.null(PK$transitChain))
    {
      dose$RA <- dose$RA | dose$PO
      dose$RArate <- dose$RArate | enteralRate
      dose$PO <- FALSE
    }
    # Saturable oral absorption (gabapentin): each oral dose is scaled by the
    # fraction absorbed at its own size, in mg per administration.  The dose is
    # in the base unit here, and the base unit times mg_Conv is mg for every
    # concentration unit.  Scaled once, here, each dose is then an ordinary
    # input to whichever engine runs; see oralSaturationFraction().  Each dose
    # takes its own row's mg_Conv, and this runs before the slow RA depot
    # below adds rows, while mg_Conv still has one entry per row: multiplied
    # whole, mg_Conv was recycled against the oral rows, which warned whenever
    # the table held other routes too.  (Claude Code, 2026-10-17.)
    # An absorption rate that depends on the size of each oral dose
    # (suzetrigine, R/advanceMichaelisMenten.R): the engine reads the dose
    # as given, in mg per administration, before any scaling below.
    if (!is.null(PK$michaelisMenten$kaDoseDependence) ||
        !is.null(PK$michaelisMenten$oralPaths))
      dose$DoseMg <- dose$Dose * mg_Conv
    # Doses given at the same time by the same route are one administration
    # (two 600 mg gabapentin rows are 1200 mg swallowed together), so the
    # fraction is read at their sum and applied to each: read row by row, two
    # co-timed 8 mg buprenorphine rows gave 31% more than one 16 mg row
    # (Devin's audit for Charles Minto, 2026-12-09)
    pooledFraction <- function(rows, block) {
      mg <- dose$Dose[rows] * mg_Conv[rows]
      total <- stats::ave(mg, dose$Time[rows], FUN = sum)
      oralSaturationFraction(total, block)
    }
    if (!is.null(PK$oralSaturation) && any(dose$PO))
      dose$Dose[dose$PO] <- dose$Dose[dose$PO] * pooledFraction(dose$PO, PK$oralSaturation)
    # The same for sublingual doses whose bioavailability falls with the dose
    # (buprenorphine): bioavailability_SL is the small-dose limit.
    if (!is.null(PK$sublingualSaturation) && any(dose$SL))
      dose$Dose[dose$SL] <- dose$Dose[dose$SL] * pooledFraction(dose$SL, PK$sublingualSaturation)

    # A subcutaneous bioavailability that depends on the size of each
    # injection (insulin glargine, Tham 2017: (dose / 35 U)^-0.300): each SC
    # dose is scaled by the factor for its own size, before the slow-depot
    # copy below is made (so it carries the scaled dose) and before the
    # zero-order share is split off, as Tham's equations apply F to both
    # parts.
    if (!is.null(PK$scDoseBioavailability) && any(dose$RA))
      dose$Dose[dose$RA] <- dose$Dose[dose$RA] *
        doseSizeFactor(doseInDosingUnits(dose$Dose[dose$RA], PK, mg_Conv[dose$RA]),
                       PK$scDoseBioavailability)

    # A drug with a slow second RA depot (ka_RA_slow in its model; see
    # getDrugPK()) absorbs each RA dose through two parallel depots.  The
    # dose rows are duplicated, the copy flagged as the internal route
    # "RAslow"; the split of the dose is carried by the two bioavailabilities,
    # so each copy keeps the whole dose.
    dose$RAslow <- rep(FALSE, nrow(dose))
    hasSlowRA <- any(vapply(PK$PK, function(s) isTRUE(s$ka_RAslow > 0), logical(1)))
    if (hasSlowRA && any(dose$RA))
    {
      slowRows <- dose[dose$RA, , drop = FALSE]
      slowRows$RA <- FALSE
      slowRows$RAslow <- TRUE
      slowRows$RArate <- FALSE
      slowRows$Bolus <- FALSE
      dose <- rbind(dose, slowRows)
      dose <- dose[order(dose$Time), , drop = FALSE]
    }

    # A drug with a second oral depot (ka_PO2 in its model; see getDrugPK())
    # absorbs each oral dose through two parallel depots, each with its own
    # lag.  As for the slow RA depot, the dose rows are duplicated, the copy
    # flagged as the internal route "PO2", and the split of the dose is
    # carried by the two bioavailabilities.  After the saturation scaling, so
    # that both copies carry the scaled dose.
    dose$PO2 <- rep(FALSE, nrow(dose))
    hasPO2 <- any(vapply(PK$PK, function(s) isTRUE(s$ka_PO2 > 0), logical(1)))
    if (hasPO2 && any(dose$PO))
    {
      secondRows <- dose[dose$PO, , drop = FALSE]
      secondRows$PO <- FALSE
      secondRows$PO2 <- TRUE
      dose <- rbind(dose, secondRows)
      dose <- dose[order(dose$Time), , drop = FALSE]
    }

    # Zero-order subcutaneous input (insulin lispro and glargine, and the
    # premixes with lispro):
    # the zero-order share of each SC dose becomes a piecewise-constant rate,
    # into the circulation or into the depot; see R/subcutaneous.R.
    # An oral release into the gut (canagliflozin) rides on the same
    # machinery: the oral doses become tissue-depot doses, whose depot carries
    # the oral absorption (getDrugPK(), oralReleaseToTissueDepot()).
    if (isTRUE(PK$zeroOrderPO) && any(dose$PO))
    {
      dose$RA <- dose$RA | dose$PO
      dose$PO <- FALSE
    }
    dose <- expandZeroOrderSC(dose, PK$zeroOrderSC, maximum)
    scWindows <- attr(dose, "releaseWindows")
    if (!is.null(scWindows))
    {
      # A release into the depot starts once the depot's lag has passed (the
      # engines add tlag_RA to its rate rows); one into the circulation does
      # not take that lag.
      if (identical(PK$zeroOrderSC$into, "depot"))
        scWindows$to <- scWindows$to + max(0, PK$PK[[1]]$tlag_RA, na.rm = TRUE)
      releaseWindows <- rbind(releaseWindows, scWindows)
    }

    # Target-controlled infusion.  A "Plasma target" or "Effect site target"
    # row (Dose = the target concentration, which is already in the units Cp
    # and Ce come out in) is replaced by the infusion rows the TCI controller
    # would run; see tci.R.  The schedule is also returned, in display units,
    # for the rate panel of the plot and for export.
    tci <- NULL
    if (any(isTciUnit(dose$Units)))
    {
      # The controller inverts one system; it cannot target a sum of them, nor
      # a drug whose plotted curve is not its concentration by mass: an INR,
      # an ACT, a biliary store (oxaliplatin), a serum osmolality (mannitol, baseline included: a target of
      # 310 drove the osmolality to 462, its rates labelled in mg; Carbon's
      # second UI audit, 2026-11-15, F6) or a molar concentration.
      if (!is.null(PK$parallelSystems) || !is.null(PK$inr) || !is.null(PK$act) ||
          !is.null(PK$osmotic) || !is.null(PK$molar) ||
          !is.null(PK$biliaryStore))
        stop("Target-controlled infusion is not available for a drug ",
             "simulated as several parallel systems, or plotted as an INR, an ACT, ",
             "an osmolality or a molar concentration, or with a biliary store.")
      # Nor a drug off the linear closed-form engines, whose controller it is:
      # the saturable and transit-chain engines took the pump's 10-second rate
      # steps as boluses, a minute's drug each, and a target of 2 reached 11
      # to 12 (phenytoin, enalapril, exenatide); nor a concentration the rate
      # panel cannot label in mass per minute (pg, mcU, IU) (Carbon's third
      # UI audit, 2026-11-15, C5)
      if (!is.null(PK$michaelisMenten) || !is.null(PK$transitChain))
        stop("Target-controlled infusion is not available for a drug simulated ",
             "numerically (saturable elimination or a transit chain).")
      # Nor a drug whose parameters change with the dose or partway through
      # the course (dose-size systems, a dose phase, busulfan's course
      # steps): the controller plans on the first PK set only, and a target
      # held across dabigatranHip's phase boundary fell 47% below it
      # (Carbon's repository audit, 2026-11-18; no shipped drug offers a
      # target unit with these, but a Drug Library edit could add one).
      if (isTRUE(PK$doseDependent) || !is.null(PK$dosePhase) || !is.null(PK$courseSteps))
        stop("Target-controlled infusion is not available for a drug whose ",
             "parameters change with the dose size or during the course.")
      # Nor while a clinical event or an antiseizure interaction switches the
      # drug to another PK set: the controller plans on the first, and a
      # dexmedetomidine target of 0.6 on bypass reached 1.2, a lamotrigine
      # target of 5 beside valproate 8.8 (Carbon's second repository audit,
      # 2026-11-19, A2-F9; again only a Drug Library edit offers it).
      eventSets <- setdiff(PK$pkEvents, PK_EVENT_DEFAULT)
      if (!is.null(PK$interactionEvents) ||
          any(gsub(" ", "", as.character(events$Event)) %in% eventSets))
        stop("Target-controlled infusion is not available while a clinical ",
             "event or an antiseizure interaction changes the drug's parameters.")
      if (!isTRUE(PK$Concentration.Units %in% c("mcg", "ng")))
        stop("Target-controlled infusion is available only for a drug plotted ",
             "in mcg/mL or ng/mL.")
      # The pump computes its rates from the model it was programmed with:
      # the drug's own, except for a drug the Bayesian update individualized
      # (R/bayesian.R), whose patient received the rates the library's model
      # chose, so that a measurement can move the estimate and the
      # individual's curve shows where the patient really was (Shafer,
      # 2026-11-14).
      pump <- if (is.null(PK$tciModel)) PK else PK$tciModel
      # With a physiology event at time 0 the pump plans on that physiology,
      # as it plans on the sliders' without events (ChatGPT's review of PR
      # #796, finding 1: it planned on normal and overshot 5.96 against 3)
      pump <- physiologyEventPump(pump)
      schedule <- tciSchedule(dose, pump, maximum)
      dose <- schedule$dose
      tci <- tciDisplay(schedule, PK)
    }

    events <- events[,c(1,2)]
    # An antiseizure interaction (R/antiseizureInteractions.R) gives the drug
    # one PK set per segment of its clearance multiplier, and the event table
    # that switches between them, in place of any clinical event: no drug an
    # interaction can change has a clinical-event PK set of its own.
    if (!is.null(PK$interactionEvents)) events <- PK$interactionEvents

    # A clearance that steps at fixed times after the course's first dose
    # (PK$courseSteps, getDrugPK(); busulfan) is switched by events built from
    # this drug's own first dose, likewise in place of any clinical event.
    if (!is.null(PK$courseSteps) && is.null(PK$interactionEvents))
    {
      given <- dose$Time[dose$Dose > 0]
      events <- if (length(given) == 0) events[0, ] else
        data.frame(Time = min(given) + PK$courseSteps$after,
                   Event = PK$courseSteps$event, stringsAsFactors = FALSE)
      PK$pkEvents <- c(PK$pkEvents, PK$courseSteps$event)
    }

    pkSets <- PK$PK
    pkEvents <- PK$pkEvents

    events$Event <- gsub(" ","", events$Event)
    events <- events[events$Event %in% pkEvents,]
    # In time order, ties kept in the order entered: the engine applies the
    # rows in order, each from its time on, so an event added after a later
    # one (Add event appends) overrode it (Carbon's fourth UI audit,
    # 2026-11-15, M7).  A table already in order is unchanged.
    events <- events[order(as.numeric(events$Time)), , drop = FALSE]

    # The times at which the central compartment is emptied (protamine; see
    # PK$neutralization in getDrugPK() and advanceClosedForm1()).  Read from
    # the CLINICAL event table, here, before the physiology events interleave
    # with it: from there on the clinical name is carried forward into every
    # later segment's merged key (physiologyEventKey()), so the engine matches
    # these times rather than the event's name and empties the compartment
    # once rather than again at each later physiology step.
    neutralizeAt <- if (is.null(PK[["neutralization"]])) numeric(0) else
      as.numeric(events$Time[as.character(events$Event) ==
                               PK[["neutralization"]][["event"]]])

    # Physiology events (R/physiologyEvents.R): the drug's PK sets were built
    # once per physiology state and merged, keyed by clinical event and state;
    # the clinical events and the physiology events are interleaved on one
    # time line, and the event engine switches between the merged sets,
    # carrying the amounts across each switch (convertState()).  The
    # antiseizure interactions, which replace the event table with their own
    # segments, take precedence (the drug was held at normal physiology).
    # A rate into the tissue depot (mg/hr RA, or an oral release carried on
    # it) is one the event engine does not carry (advanceClosedForm1()), so
    # such a dose table keeps normal physiology throughout and says so,
    # rather than stopping (ChatGPT's review of PR #796, finding 4).
    physiologyEventsIgnored <- NULL
    if (!is.null(PK[["physiologyEvents"]]) && nrow(PK[["physiologyEvents"]]) > 0 &&
        isTRUE(any(dose$RArate)))
      physiologyEventsIgnored <- paste("a rate into the tissue depot (an RA infusion or",
                                       "an extended-release oral form) cannot switch",
                                       "physiology during a run")
    if (!is.null(PK[["physiologyEvents"]]) && is.null(PK$interactionEvents) &&
        nrow(PK[["physiologyEvents"]]) > 0 && is.null(physiologyEventsIgnored))
    {
      events <- physiologyEventTimeline(events, PK[["physiologyEvents"]])
      pkEvents <- names(PK$PK)
    }

    # A drug that forms an active metabolite takes its own route, because the
    # metabolite is advanced alongside the parent over the union of the two
    # drugs' eigenvalues.
    hasMetabolite <- !is.null(pkSets[[1]]$metabolite)

    # The threshold, in the units the engines simulate.  An osmotic agent is
    # plotted as serum osmolality, baseline + fraction x Cp (below), and its
    # threshold is set on that axis, so it is mapped back to a concentration.
    # One at or below the baseline can never be reached and is treated as no
    # threshold.
    emerge <- PK$endCe
    if (!is.null(PK$osmotic) && length(emerge) == 1 && !is.na(emerge) && emerge > 0)
      emerge <- max(0, (emerge - PK$osmotic$baseline) / PK$osmotic$fraction)
    # So is a factor concentrate's, set on the patient's total activity: the
    # engines simulate only the infused activity (R/factorBaselines.R).
    if (!is.null(PK$endogenousActivity) && length(emerge) == 1 && !is.na(emerge) && emerge > 0)
      emerge <- max(0, emerge - PK$endogenousActivity)

    # The engines, for one dose table and one drug's PK sets.
    runEngines <- function(dose, pkSets)
    {
      if (length(pkEvents) == 1 | nrow(events) == 0)
      {
        if (hasMetabolite)
        {
          results <- advanceClosedFormMetabolite(dose, pkSets[[1]], maximum, plotRecovery, emerge)
        } else if (sum(dose$PO) + sum(dose$IM) + sum(dose$IN) + sum(dose$SL) +
                   sum(dose$RA) + sum(dose$RAslow) + sum(dose$RArate) +
                   sum(dose$PO2) == 0)
        {
          results <- advanceClosedForm0(dose,pkSets[[1]], maximum, plotRecovery, emerge)
        } else {
          results <- advanceClosedFormPO_IM_IN(dose,pkSets[[1]], maximum, plotRecovery, emerge)
        }
      } else {
        if (hasMetabolite)
          stop("A drug with an active metabolite cannot yet switch kinetics on a ",
               "clinical event; advanceClosedForm1() carries no metabolite ",
               "coefficients.")
        # Process Events
        defaultEvent <- data.frame(
          Time = 0,
          Event = PK_EVENT_DEFAULT
        )
        if (events$Time[1] > 0)
          events <- rbind(defaultEvent,events)
        events <- events[events$Time < maximum,]
        events <- rbind(events, events[nrow(events),])
        events$Time[nrow(events)] <- maximum
        results <- advanceClosedForm1(dose, events, pkSets, maximum, plotRecovery, emerge,
                                      neutralizeAt = neutralizeAt)
      }
      results
    }

    # A drug with more than one oral formulation (morphine tablets and
    # liquid; see oralFormulationSet() in getDrugPK.R) runs once for each.
    # The default run carries every dose except the other formulations' oral
    # ones, which it gives as zero; each further run carries only its own
    # formulation's oral doses, on PK sets that differ only in their oral
    # absorption.  Zeroing rather than dropping rows keeps every run on the
    # same time line (the formulations share their lag), so the series add
    # point by point, which is exact because the disposition is linear.  The
    # effect-site states add the same way, and the time until threshold is
    # solved once from their sum.  (Claude Code, 2026-10-10, at the request of
    # Steven L. Shafer.)
    formulation <- doseFormulation(dose$Units)
    others <- names(PK$oralFormulations)
    other <- dose$PO & formulation %in% others
    # A drug plotted as the sum of parallel systems (ketorolac's S and R
    # enantiomers; see parallelSystemSets() in getDrugPK.R) runs once for each,
    # every dose scaled by that system's share, and the runs are added.  The
    # systems share the doses, their lags and the effect site, so every run is
    # on the same time line.  getDrugPK() refuses them alongside further oral
    # formulations.  A system limited to some routes (meloxicam's oral and
    # intravenous fits) gets the other routes' doses as zero, not dropped, so
    # that it stays on the same time line; its absorption parameters must
    # then match the other systems' (the same lags), which the drug ensures.
    shareOf <- function(dose, fraction, routes = NULL) {
      if (!is.null(fraction)) dose$Dose <- dose$Dose * fraction
      if (!is.null(routes)) dose$Dose[!doseRoute(dose$Units) %in% routes] <- 0
      dose
    }
    if (isTRUE(PK$doseDependent))
    {
      # Parameters that depend on the size of each injection or tablet (the
      # Tham human insulins: CL/F and regular insulin's ka; maraviroc: ka and
      # the fraction absorbed, Chan 2008): each dose size is its own linear
      # system, simulated with the PK for that size (doseSizePK(),
      # R/getDrugPK.R) on the doses of that size, the others given as zero
      # so that every run is on the same time line, and the runs are added.
      # A dose is a subcutaneous injection or a plain oral dose; a scheduled
      # dose has already been expanded into its repeats, each its own row.
      sc <- dose$RA | dose$RAslow | dose$PO
      if (any(!sc & dose$Dose != 0))
        stop("A dose-dependent model takes subcutaneous injections or oral doses only: ",
             paste(unique(dose$Units[!sc & dose$Dose != 0]), collapse = ", "))
      size <- round(doseInDosingUnits(dose$Dose, PK, mg_Conv), 9)
      parts <- list()
      for (d in unique(size[sc & dose$Dose != 0]))
      {
        own <- dose
        own$Dose[!(sc & size == d)] <- 0
        parts[[length(parts) + 1]] <- runEngines(own, doseSizePK(PK, d)$PK)
      }
      if (length(parts) == 0) parts <- list(runEngines(dose, pkSets))
      results <- superposeEngineResults(parts, plotRecovery, emerge)
    } else if (!is.null(PK$biliaryStore))
    {
      # A biliary store that fills, then empties once, on each course's own
      # clock (oxaliplatin, Bastian 2003): the whole dose table at once,
      # exactly, by matrix exponential, each course its own system and the
      # courses added.  No clinical-event PK switching (getDrugPK() refuses
      # further PK sets).  See R/advanceBiliaryStore.R.
      results <- advanceBiliaryStore(dose, PK, maximum, plotRecovery, emerge)
    } else if (!is.null(PK$transitChain))
    {
      # Transit-chain absorption (enalapril): the whole dose table at once,
      # exactly, by matrix exponential, because a chain of N identical
      # compartments has an eigenvalue repeated N times and the closed-form
      # coefficients all divide by differences of rate constants.  The engine
      # advances the parent and its active metabolite together and returns
      # both, so this dispatch comes before runEngines(), whose metabolite
      # route convolves exponential amplitudes a defective system does not
      # have.  No clinical-event PK switching, no parallel systems or extra
      # oral formulations (getDrugPK() refuses them).
      # See R/advanceTransitChain.R.
      results <- advanceTransitChain(dose, PK, maximum, plotRecovery, emerge)
    } else if (!is.null(PK$michaelisMenten))
    {
      # Saturable elimination (phenytoin): the whole dose table at once, by
      # numerical integration, because superposition does not hold; see
      # R/advanceMichaelisMenten.R.  No clinical-event PK switching, no
      # parallel systems or extra oral formulations (getDrugPK() refuses them).
      results <- advanceMichaelisMenten(dose, PK, maximum, plotRecovery, emerge)
    } else if (!is.null(PK$dosePhase))
    {
      # Dabigatran after total hip replacement (R/drugs_dabigatranHip.R):
      # absorption and clearance are lower for doses given on the day of surgery
      # and the next day than for later doses.  Each dose keeps the phase it was
      # given in (dose-time semantics), so the two phases are independent linear
      # systems that superpose: doses before the switch run on the day-0-1 PK
      # set, doses at or after it on the day-2-10 set.
      d <- shareOf(dose, PK$doseFraction)
      early <- d; early$Dose[d$Time >= PK$dosePhase$at] <- 0
      late  <- d; late$Dose[d$Time  < PK$dosePhase$at]  <- 0
      # Each phase run is a single, constant-parameter system, so it goes
      # straight to the standard engine rather than through runEngines(), whose
      # event logic would read the drug's two PK keys as clinical-event sets.
      runPhase <- function(dsub, set)
        if (sum(dsub$PO) + sum(dsub$IM) + sum(dsub$IN) + sum(dsub$SL) +
            sum(dsub$RA) + sum(dsub$RAslow) + sum(dsub$RArate) +
            sum(dsub$PO2) == 0)
          advanceClosedForm0(dsub, set, maximum, plotRecovery, emerge)
        else
          advanceClosedFormPO_IM_IN(dsub, set, maximum, plotRecovery, emerge)
      parts <- list(runPhase(early, pkSets[[PK_EVENT_DEFAULT]]),
                    runPhase(late,  pkSets[[PK$dosePhase$late]]))
      results <- superposeEngineResults(parts, plotRecovery, emerge)
    } else if (!is.null(PK$inr))
    {
      # An INR drug (R/inr.R).  Warfarin runs its own S-warfarin system and the
      # R-warfarin parallel system; fluindione and acenocoumarol (the
      # indirect-response model) have only their own system.  The systems are
      # not added -- inrEngineResults() turns them into the plotted INR.
      parts <- list(runEngines(shareOf(dose, PK$doseFraction, PK$routes), pkSets))
      if (!is.null(PK$parallelSystems))
        for (sys in PK$parallelSystems)
          parts[[length(parts) + 1]] <- runEngines(
            shareOf(dose, sys$doseFraction, sys$routes), sys$PK)
      results <- inrEngineResults(parts, PK$inr)
    } else if (!is.null(PK$act))
    {
      # An ACT drug (heparin on bypass, R/act.R): the anti-factor Xa activity is
      # simulated by the ordinary intravenous engine and then turned, point by
      # point, into the activated clotting time it produces.
      base <- runEngines(shareOf(dose, PK$doseFraction), pkSets)
      results <- actEngineResults(base, PK$act)
    } else if (!is.null(PK$parallelSystems))
    {
      parts <- list(runEngines(shareOf(dose, PK$doseFraction, PK$routes), pkSets))
      for (sys in PK$parallelSystems)
        parts[[length(parts) + 1]] <- runEngines(
          shareOf(dose, sys$doseFraction, sys$routes), sys$PK)
      # A drug plotted as the sum of independent linear systems (ketorolac's
      # enantiomers): the parts are added.
      results <- superposeEngineResults(parts, plotRecovery, emerge)
    } else if (!any(other))
    {
      results <- runEngines(shareOf(dose, PK$doseFraction), pkSets)
    } else {
      dose <- shareOf(dose, PK$doseFraction)
      base <- dose
      base$Dose[other] <- 0
      parts <- list(runEngines(base, pkSets))
      for (f in intersect(others, formulation[other]))
      {
        own <- dose
        own$Dose[!(other & formulation == f)] <- 0
        parts[[length(parts) + 1]] <- runEngines(own, PK$oralFormulations[[f]])
      }
      results <- superposeEngineResults(parts, plotRecovery, emerge)
    }

  # A lagged oral, IM, IN or RA dose given before maximum still puts a point of
  # the time line where its absorption starts, which can be after maximum
  # (simulationTimeGrid()): gabapentin's lag is 19 minutes.  The series is cut
  # at maximum, with the effect-site states that ride along, so that nothing
  # returned lies outside the window either.
  results <- clipToWindow(results, maximum)

  # Lift the metabolite out into a series of its own before the parent's
  # columns are renamed.  It is folded into the metabolite drug's own row
  # later, once every drug has been simulated, because the contribution
  # crosses from one drug's entry into another's.
  metaboliteSeries <- NULL
  metaboliteCompartments <- NULL
  if (hasMetabolite)
  {
    metaboliteSeries <- data.frame(
      Time = results$Time,
      Cp   = results$CpMetabolite,
      Ce   = results$CeMetabolite
    )
    # The formed metabolite's own peripheral concentrations, added to the
    # metabolite drug's by foldMetabolites(); only those its model has.
    met <- pkSets[[1]]$metabolite
    metaboliteCompartments <- data.frame(Time = results$Time)
    if (isTRUE(met$k21 > 0)) metaboliteCompartments$V2 <- results$C2Metabolite
    if (isTRUE(met$k31 > 0)) metaboliteCompartments$V3 <- results$C3Metabolite
    if (ncol(metaboliteCompartments) == 1) metaboliteCompartments <- NULL
    results$CpMetabolite <- NULL
    results$CeMetabolite <- NULL
    results$C2Metabolite <- NULL
    results$C3Metabolite <- NULL
  }

  # The peripheral concentrations and the depot (R/compartments.R), lifted off
  # before the columns are renamed, and kept only for the compartments the
  # drug has.
  lifted <- liftCompartments(results, PK, dose)
  results <- lifted$results

  # The effect-site states behind the Recovery column, which the engines carry
  # out as attributes.  foldMetabolites() needs them: a drug that also receives
  # an active metabolite has to solve for its time until threshold from the
  # combined effect site, because recovery times do not add.  Lifted off rather
  # than left on `wide`, which is copied around the pipeline.
  recoveryStates           <- attr(results, "recoveryStates")
  metaboliteRecoveryStates <- attr(results, "metaboliteRecoveryStates")
  attr(results, "recoveryStates")           <- NULL
  attr(results, "metaboliteRecoveryStates") <- NULL

  names(results) <- c("Time", "Plasma","Effect Site", "Recovery")

  # An osmotic agent is shown as the serum osmolality it produces: the
  # patient's baseline plus the net rise its plasma concentration causes.  See
  # R/drugs_mannitol.R.  Such a drug has no effect site, so only the plasma
  # column changes.
  if (!is.null(PK$osmotic))
  {
    results$Plasma <- PK$osmotic$baseline + PK$osmotic$fraction * results$Plasma
  }
  # A factor concentrate is shown as the activity it leaves in the patient:
  # the patient's own baseline plus the infused activity the engines
  # simulated (R/factorBaselines.R).
  if (!is.null(PK$endogenousActivity))
  {
    results$Plasma <- PK$endogenousActivity + results$Plasma
    if (!all(is.na(results$"Effect Site")))
      results$"Effect Site" <- PK$endogenousActivity + results$"Effect Site"
  }

  # The factor VIII a VWF concentrate protects (R/vwfFactorVIII.R), from the
  # VWF:RCo the patient now has, drawn as the drug its block names
  if (!is.null(PK$factorVIIIResponse))
  {
    r <- PK$factorVIIIResponse
    # A concentrate that carries factor VIII (Humate-P) adds it to the pool:
    # each dose row in 10 IU of VWF:RCo (or 10 IU per minute) is
    # Dose x 10 / ratio IU of factor VIII into r$volume litres, so
    # Dose / (ratio x volume) IU/dL
    input <- NULL
    if (!is.null(r$ratio))
    {
      scale <- 1 / (r$ratio * r$volume)
      input <- list(bolusTime = dose$Time[dose$Bolus],
                    bolus     = dose$Dose[dose$Bolus] * scale,
                    rateTime  = dose$Time[!dose$Bolus],
                    rate      = dose$Dose[!dose$Bolus] * scale)
    }
    metaboliteSeries <- data.frame(
      Time = results$Time,
      Cp   = vwfFactorVIIISeries(results$Time, results$Plasma, r, input),
      Ce   = NA_real_
    )
    # Not linear in the VWF:RCo: not to be added to another parent's, and
    # with no states for a time until threshold (foldMetabolites()); its
    # pre-dose level, the steady state on the patient's own VWF:RCo, is what
    # normalisation subtracts, as for a factor concentrate
    attr(metaboliteSeries, "nonlinear") <- TRUE
    # whether this concentrate was given at all inside the plot: a drug left
    # at 0 in the dose table (the startup menu's rows) draws only the
    # patient's own factor VIII and does not count as a second concentrate
    attr(metaboliteSeries, "exposed") <-
      any(suppressWarnings(as.numeric(dose$Dose)) > 0, na.rm = TRUE)
    attr(metaboliteSeries, "baseline") <-
      r$baseline / (1 - r$imax * r$vwfBaseline / (r$ic50 + r$vwfBaseline))
  }

  # A dose given but still being released at a zero-order rate is drug the
  # patient has already received; stopping delivery would not stop it, and the
  # engines' recovery states do not hold it, so the time until threshold is
  # not reported until the release ends, as through a lag.
  if (plotRecovery && !is.null(results$Recovery))
    results$Recovery <- releaseWindowsUnreported(results$Recovery, results$Time, releaseWindows)

  out <- finishDrugSeries(results, PK, maximum, plotRecovery)
  out$wide             <- results
  out$metaboliteSeries <- metaboliteSeries
  out$compartments     <- lifted$compartments
  out$metaboliteCompartments <- metaboliteCompartments
  out$metaboliteName   <- PK$metaboliteName
  out$recoveryStates           <- recoveryStates
  out$metaboliteRecoveryStates <- metaboliteRecoveryStates

  out$tci              <- tci
  out$physiologyEventsIgnored <- physiologyEventsIgnored
  out$scheduled        <- expanded$scheduled

  return(out)
}
