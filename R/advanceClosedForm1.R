# Closed form, multiple PK sets
#
# EXTRAVASCULAR DOSES (oral, sublingual, intramuscular, intranasal, regional
# anesthesia)
# =====================================================
# Until 2026-10-07 this engine had no extravascular route at all.  A dose was
# either a bolus or, failing that, an infusion rate, so "10 mg PO" became a
# 10 mg/min infusion that ran until the next rate change.  No drug in the
# library had both a PK event and an extravascular route, so nothing hit it,
# but any such drug would have been wrong by orders of magnitude.
#
# The other engines carry an absorbed dose as an extra exponential state at ka.
# That does not survive a change of PK set here: convertState() maps the three
# disposition states to compartment amounts and back, and an absorption state
# is a mode of the augmented system (depot -> central), not of the disposition.
# So the depot is carried as what it physically is, an AMOUNT, which a change
# in disposition does not touch:
#
#     G(t) = G(t0) exp(-ka (t - t0)) + F x (dose landing in the depot)
#
# and its output, ka G(t), is an exponentially decaying input to the central
# compartment.  Over a step of length dt with the depot at G at its start, the
# disposition state for eigenvalue lambda_j, whose response to a unit bolus is
# b_j = p_coef_bolus_lj, gains
#
#     b_j ka G (exp(-ka dt) - exp(-lambda_j dt)) / (lambda_j - ka)
#
# (or b_j ka G dt exp(-ka dt) when lambda_j = ka), which is exact.  That
# increment is added to the infusion term, so it is advanced, carried across a
# change in PK and zeroed at the event instant exactly as an infusion is.  The
# plasma is still the sum of the three disposition states: drug in the depot is
# not in the plasma.  Bioavailability is that of the PK set in force when the
# dose lands; ka is that of the set in force over each step; an absorption lag
# moves the dose later, as in advanceClosedFormPO_IM_IN(), with the same
# not-yet-absorbed mask on the time until threshold (pendingDoseTimes()).
#
# Rewritten by Claude Code at the request of Steven L. Shafer, 2026-10-07;
# checked against advanceClosedFormPO_IM_IN() with a single PK set, and across
# a change in PK against simulating the two sides separately, by
# tests/testthat/test-closedForm1-extravascular.R.
#
# NEUTRALISATION (`neutralizeAt`; protamine after cardiopulmonary bypass)
# ======================================================================
# Every other clinical event changes the PARAMETERS and carries the amounts
# across (convertState()).  A neutralisation event instead resets ONE STATE:
# at its time the central compartment is emptied and the peripheral amounts
# carry over, which is how Jia 2015 represents protamine, and the slow return
# of that peripheral drug is the heparin rebound (R/drugs_heparin.R,
# neutralizeState()).  `neutralizeAt` is the times at which it happens, in
# minutes, not the event's name: with physiology events in the same run the
# clinical name is carried forward into every later segment's merged key
# (physiologyEventKey()), so matching by name would empty the compartment
# again at each later physiology step, where matching by time empties it once.
# It is applied AFTER convertState(), so a drug whose parameters also change
# at that instant is neutralised in the new set's coordinates; and after the
# bolus at that time has been reversed, so a dose given at the same instant
# as the reversal survives it (reversal, then the next dose), which is the
# order a clinician would read.  Drug still in a depot is untouched: it is
# not in the central compartment, and it goes on being absorbed afterwards.
# (Claude Code, 2026-12-13, at the request of Steven L. Shafer.)
advanceClosedForm1 <- function(dose, events, pkSets, maximum, plotRecovery, emerge,
                               neutralizeAt = numeric(0))
{
  ##############################
  # Begin closed form approach #
  ##############################

  # Older callers, and some tests, build the dose table by hand without the
  # route columns simCpCe() adds.
  # "RAslow" is the slow second depot of an RA dose (see getDrugPK()).
  # "PO2" is the second depot of an oral dose (see getDrugPK()).
  routes <- c("PO", "IM", "IN", "SL", "RA", "RAslow", "PO2")
  for (r in routes) if (is.null(dose[[r]])) dose[[r]] <- rep(FALSE, nrow(dose))
  extravascular <- dose$PO | dose$IM | dose$IN | dose$SL | dose$RA | dose$RAslow | dose$PO2
  # A continuous perineural infusion ("mg/hr RA") is a rate into the tissue
  # depot, which this engine does not carry; it would otherwise be run as an
  # intravenous infusion.  No drug that offers it has a PK event.
  if (!is.null(dose$RArate) && any(dose$RArate))
    stop("A continuous RA infusion (mg/hr RA) cannot yet be combined with a ",
         "clinical event that changes the PK.")

  # The PK set in force at time t: the last event at or before it
  # (pkEventIndex()).
  eventIndexAt <- function(t) pkEventIndex(t, events$Time)
  pkField <- function(set, name) {
    x <- set[[name]]
    if (is.null(x) || is.na(x)) 0 else x
  }

  # Absorption lags move the dose later, using the lag of the PK set in force
  # when the dose was given.
  givenAt <- dose$Time
  lagOf <- function(set, r) {
    if (pkField(set, paste0("ka_", r)) <= 0) set <- pkSets[[PK_EVENT_DEFAULT]]
    pkField(set, paste0("tlag_", r))
  }
  givenEvent <- eventIndexAt(givenAt)
  for (r in routes)
  {
    for (k in which(dose[[r]]))
      dose$Time[k] <- dose$Time[k] + lagOf(pkSets[[events$Event[givenEvent[k]]]], r)
  }

  # Create timeline
  #
  # An extravascular dose gets the instant before it, as a bolus does: the
  # concentration does not jump, but the time until threshold does, and without
  # that point the plotted series would interpolate straight across the jump.
  # A lagged dose also contributes the instant it was GIVEN, so that the window
  # over which recovery cannot be reported starts where it should.  Neither adds
  # anything to a run with no extravascular dose.
  knots <- c(dose$Time, events$Time, events$Time - PRE_DOSE_OFFSET,
             dose$Time[dose$Bolus | extravascular] - PRE_DOSE_OFFSET,
             givenAt[givenAt < dose$Time])
  # Nothing past the end of the run: the event segments stop at maximum, so a
  # point beyond it -- a dose its lag pushes past the end -- would never be
  # advanced.
  #
  # The fill starts at a minute (or maximum / GRID_FINE_POINTS on a plot
  # longer than a day; R/simulationTimeGrid.R).  This engine has always read
  # its start from pkSets$default$lambda_4, which no PK set carries, so
  # 0.693 / NULL was numeric(0) and min(numeric(0), 1) a minute; it was surely
  # meant to be ke0, as in the other engines.  Kept at a minute deliberately,
  # so that the dexmedetomidine bypass runs -- then the only drug that reached
  # this engine -- are drawn on exactly the line they always were.  (Claude
  # Code, 2026-10-07.)  The effect site is exact over every step since
  # 2026-11-19 (effectSiteExact(), below), so the fill sets only where the
  # curve is drawn, not its accuracy.
  timeLine <- simulationTimeGrid(knots[knots <= maximum], maximum, start = 1)
  L <- length(timeLine)

  # Create bolusLine, infusionLine and the amounts landing in each depot
  inputs    <- doseLines(dose, timeLine, routes)
  bolusLine <- inputs$bolus
  rate      <- inputs$rate
  dt        <- inputs$dt
  depotLine <- matrix(0, L, length(routes), dimnames = list(NULL, routes))
  for (r in routes) depotLine[, r] <- inputs[[r]]

  # The PK set in force at each point: the last event at or before it, as
  # the dose lags above read it.
  eventIndex <- eventIndexAt(timeLine)
  pkLine <- events$Event[eventIndex]

  # Set up time varying parameters
  parameters <-   as.data.frame(
    cbind(
      v1  = purrr::map_dbl(pkSets, "v1"),
      k10 = purrr::map_dbl(pkSets, "k10"),
      k12 = purrr::map_dbl(pkSets, "k12"),
      k13 = purrr::map_dbl(pkSets, "k13"),
      k21 = purrr::map_dbl(pkSets, "k21"),
      k31 = purrr::map_dbl(pkSets, "k31"),
      ke0 = purrr::map_dbl(pkSets, "ke0"),
      lambda_1 = purrr::map_dbl(pkSets, "lambda_1"),
      lambda_2 = purrr::map_dbl(pkSets, "lambda_2"),
      lambda_3 = purrr::map_dbl(pkSets, "lambda_3"),
      p_coef_bolus_l1 = purrr::map_dbl(pkSets, "p_coef_bolus_l1"),
      p_coef_bolus_l2 = purrr::map_dbl(pkSets, "p_coef_bolus_l2"),
      p_coef_bolus_l3 = purrr::map_dbl(pkSets, "p_coef_bolus_l3"),
      p_coef_infusion_l1 = purrr::map_dbl(pkSets, "p_coef_infusion_l1"),
      p_coef_infusion_l2 = purrr::map_dbl(pkSets, "p_coef_infusion_l2"),
      p_coef_infusion_l3 = purrr::map_dbl(pkSets, "p_coef_infusion_l3")
    ))
  # Absorption, which not every PK set carries.  An event set that leaves a
  # route out (a bypass set fitted to intravenous data, say) does not stop the
  # gut absorbing: the route keeps the default set's ka and bioavailability.
  for (r in routes)
  {
    ka  <- vapply(pkSets, pkField, numeric(1), name = paste0("ka_", r))
    bio <- vapply(pkSets, pkField, numeric(1), name = paste0("bioavailability_", r))
    missing <- ka <= 0
    ka[missing]  <- ka[[PK_EVENT_DEFAULT]]
    bio[missing] <- bio[[PK_EVENT_DEFAULT]]
    parameters[[paste0("ka_", r)]] <- ka
    parameters[[paste0("bioavailability_", r)]] <- bio
  }

  #Set up time varying parameters
  parameters$k <- parameters$k10 + parameters$k12 + parameters$k13
  # No v2 or v3: convertState() works from the rate constants, so that a set
  # without a peripheral compartment (k21 = 0, which made v2 here 0/0 when it
  # shared a run with one that had one) needs no volume for it.

  # The parameters by the row of their set, for the sets named by a vector of
  # event names.  Read by row number rather than by name: indexing a data
  # frame by row name runs pmatch() over every row for every point of the
  # time line, which with thousands of PK segments (the antiseizure
  # interactions) was a large share of the run.  The row is the one the name
  # indexed (an exact match, as pmatch() finds first; pmatch() itself for a
  # name with none), so the values are the same doubles.
  parameterRows <- rownames(parameters)
  rowsOf <- function(names) {
    r <- match(names, parameterRows)
    missing <- is.na(r)
    if (any(missing)) r[missing] <- pmatch(names[missing], parameterRows,
                                           duplicates.ok = TRUE)
    r
  }
  # One set's parameters as a list, as as.list(parameters[name, ]) gives them
  pkRow <- function(name) {
    r <- rowsOf(name)
    lapply(parameters, function(column) column[r])
  }
  pkRows <- rowsOf(pkLine)
  at <- function(name, rows) parameters[[name]][rows]

  v1  <- at("v1", pkRows)
  k10 <- at("k10", pkRows)
  k12 <- at("k12", pkRows)
  k13 <- at("k13", pkRows)
  k21 <- at("k21", pkRows)
  k31 <- at("k31", pkRows)
  ke0 <- at("ke0", pkRows)
  k   <- at("k", pkRows)
  lambda_1   <- at("lambda_1", pkRows)
  lambda_2   <- at("lambda_2", pkRows)
  lambda_3   <- at("lambda_3", pkRows)

  p_coef_bolus_l1   <- at("p_coef_bolus_l1", pkRows)
  p_coef_bolus_l2   <- at("p_coef_bolus_l2", pkRows)
  p_coef_bolus_l3   <- at("p_coef_bolus_l3", pkRows)


  infusionRows <- c(pkRows[1], pkRows[1:(L-1)]) # the prior parameters are used to move the infusion forward
  p_coef_infusion_l1   <- at("p_coef_infusion_l1", infusionRows)
  p_coef_infusion_l2   <- at("p_coef_infusion_l2", infusionRows)
  p_coef_infusion_l3   <- at("p_coef_infusion_l3", infusionRows)

  # Vectorize calculations.  The decay over the step INTO a point is that of
  # the PK set in force over the step, the same set the infusion and depot
  # increments use (infusionRows).  It used to be the set in force AT the
  # point, which for the 0.01-minute step into an event decayed states still
  # in the old set's coordinates with the new set's eigenvalues, an error of
  # about 2e-4 that convertState() then carried for the rest of the run.
  # (Found by review against a matrix-exponential solution, 2026-10-07.)
  # Between sets whose eigenvalues differ widely it was far worse: from
  # clindamycin's set into propofol's with an infusion running, the old
  # p_coef_bolus / lambda scaled by the new (1 - exp(-lambda dt)) infused 165
  # times the drug over that step and left plasma 2.4% high; see
  # tests/testthat/test-convertState.R.
  l1_dt <- exp(-at("lambda_1", infusionRows) * dt)
  l2_dt <- exp(-at("lambda_2", infusionRows) * dt)
  l3_dt <- exp(-at("lambda_3", infusionRows) * dt)

  p_bolus_l1 <- p_coef_bolus_l1 * bolusLine
  p_bolus_l2 <- p_coef_bolus_l2 * bolusLine
  p_bolus_l3 <- p_coef_bolus_l3 * bolusLine

  p_infusion_l1 <- p_coef_infusion_l1 * rate * (1 - l1_dt)
  p_infusion_l2 <- p_coef_infusion_l2 * rate * (1 - l2_dt)
  p_infusion_l3 <- p_coef_infusion_l3 * rate * (1 - l3_dt)

  # The depots, and what each delivers to the central compartment over each
  # step; see the header.  Like an infusion, the step INTO point i runs on the
  # PK set in force before it (infusionRows), whose state coordinates the
  # increment is expressed in.
  depot <- list()
  depotSteps <- list()
  for (r in routes)
  {
    if (!any(depotLine[, r] != 0)) next
    kaStep <- at(paste0("ka_", r), infusionRows)
    bio    <- at(paste0("bioavailability_", r), pkRows)
    G <- rep(0, L)
    G[1] <- bio[1] * depotLine[1, r]
    for (i in seq_len(L)[-1])
      G[i] <- G[i - 1] * exp(-kaStep[i] * dt[i]) + bio[i] * depotLine[i, r]
    Gstart <- c(0, G[-L])
    for (j in 1:3)
    {
      b   <- at(paste0("p_coef_bolus_l", j), infusionRows)
      lam <- at(paste0("lambda_", j), infusionRows)
      inc <- b * depotInput(lam, kaStep, Gstart, dt)
      if (j == 1) p_infusion_l1 <- p_infusion_l1 + inc
      if (j == 2) p_infusion_l2 <- p_infusion_l2 + inc
      if (j == 3) p_infusion_l3 <- p_infusion_l3 + inc
    }
    depot[[r]] <- G
    depotSteps[[r]] <- list(ka = kaStep, Gstart = Gstart)
  }

  p_state_l1 <- p_state_l2 <- p_state_l3 <- rep(0, L)

  # The points of each event's segment, from its start to the next event's,
  # both included, and the point of the next event itself: a range of the
  # (strictly increasing) time line, found by findInterval() rather than a
  # pass over the whole line for every event; the same points as the which()
  # it replaced, which is kept for a line that is not strictly increasing.
  ordered <- !is.unsorted(timeLine, strictly = TRUE)
  if (ordered) {
    # Every segment's first point (the first at or after its event) and last
    # (the last at or before the next event), in one pass
    segmentFirst <- findInterval(events$Time, timeLine, left.open = TRUE) + 1L
    segmentLast  <- findInterval(events$Time, timeLine)
  }
  segmentPoints <- function(i) {
    if (!ordered)
      return(which(timeLine >= events$Time[i] & timeLine <= events$Time[i + 1]))
    lo <- segmentFirst[i]
    hi <- segmentLast[i + 1]
    if (lo <= hi) lo:hi else integer(0)
  }
  pointAt <- function(i) {
    if (!ordered) return(which(timeLine == events$Time[i]))
    j <- segmentLast[i]
    if (j >= 1L && timeLine[j] == events$Time[i]) j else integer(0)
  }

  for (i in 1:(nrow(events)-1))
  {
    times <- segmentPoints(i)
    p_state_l1[times] <- advanceState(l1_dt[times], p_bolus_l1[times], p_infusion_l1[times], p_state_l1[times[1]],length(times))
    p_state_l2[times] <- advanceState(l2_dt[times], p_bolus_l2[times], p_infusion_l2[times], p_state_l2[times[1]],length(times))
    p_state_l3[times] <- advanceState(l3_dt[times], p_bolus_l3[times], p_infusion_l3[times], p_state_l3[times[1]],length(times))
    now <- pointAt(i + 1)
    if (now < L)
    {
      # Reverse Bolus Dose (It will go in when the next PK starts)
      p_state_l1[now] <- p_state_l1[now] - p_bolus_l1[now]
      p_state_l2[now] <- p_state_l2[now] - p_bolus_l2[now]
      p_state_l3[now] <- p_state_l3[now] - p_bolus_l3[now]

      # Convert state variables
      oldPK <- pkRow(events$Event[i])
      newPK <- pkRow(events$Event[i+1])
      oldState <- c(p_state_l1[now], p_state_l2[now], p_state_l3[now])
      newState <- convertState(oldState, oldPK, newPK)

      # A neutralisation event (protamine) empties the central compartment and
      # leaves the periphery; see the header and neutralizeState().  Matched by
      # TIME, because a merged physiology key carries the clinical name forward.
      if (length(neutralizeAt) > 0 && events$Time[i + 1] %in% neutralizeAt)
        newState <- neutralizeState(newState, newPK)

      p_state_l1[now] <- newState[1]
      p_state_l2[now] <- newState[2]
      p_state_l3[now] <- newState[3]

      # Infusion was processed with prior PK, so infusion is now 0.  So is
      # the depot's input over the same step, which travels with it.
      p_infusion_l1[now] <- p_infusion_l2[now] <- p_infusion_l3[now] <- 0

      # No decrement in time either
      l1_dt[now] <- l2_dt[now] <- l3_dt[now] <- 1
    }
  }


  # A NEUTRALISATION AT THE RUN'S LAST INSTANT.  simCpCe()'s runEngines() keeps
  # only the events strictly before `maximum`, which is right for every other
  # clinical event -- a parameter set in force for no time changes nothing --
  # and wrong for a reset, which is instantaneous and shows at that one point.
  # Dropped, it left the final point holding the drug the user asked to have
  # reversed, with nothing said: protamine at 120 minutes with the plot ending
  # at 120 read 3.56 IU/mL where the same table on a plot one minute longer
  # read 0 (CodeRabbit on PR #1317, 2026-12-14, reproduced before this was
  # written).  The loop above never reaches this point (`now < L`), so it is
  # done here, with the bolus at that instant taken out and put back so that
  # the order is the loop's: reversal, then the dose given at the same moment.
  if (length(neutralizeAt) > 0 && timeLine[L] %in% neutralizeAt)
  {
    atEnd <- c(p_bolus_l1[L], p_bolus_l2[L], p_bolus_l3[L])
    ending <- neutralizeState(c(p_state_l1[L], p_state_l2[L], p_state_l3[L]) - atEnd,
                              pkRow(pkLine[L])) + atEnd
    p_state_l1[L] <- ending[1]
    p_state_l2[L] <- ending[2]
    p_state_l3[L] <- ending[3]
  }

  # Wrap up, calculate Ce
  Cp <- p_state_l1 + p_state_l2 + p_state_l3
  # A bounded record of a failed calculation: how many points, the first and
  # its time and PK set.  The whole Cp vector (thousands of points on a long
  # plot) went to the log before 2026-10-14; it is still there at the
  # verbose debug level.
  bad <- which(is.na(Cp))   # is.na() is TRUE for NaN too
  if (length(bad) > 0)
  {
    first <- bad[1]
    message("Problem with calculation of Cp for ", dose$Drug[1], ": ",
            length(bad), " of ", length(Cp), " points are NA or NaN; the first at ",
            "step ", first, ", time ", signif(timeLine[first], 6),
            ", PK set \"", pkLine[first], "\"")
    outputComments("Cp:", paste(signif(Cp, 4), collapse = " "), level = DEBUG_LEVEL_VERBOSE)
    outputComments("pkLine:", paste(pkLine, collapse = " "), level = DEBUG_LEVEL_VERBOSE)
  }
  # ke0 is a per-step vector here, because the PK set can change on an event.
  # A drug with no tPeak carries zero throughout, and calculateCe() divides by
  # it; see the same guard in advanceClosedForm0().
  hasCe <- any(ke0 > 0)
  Ce <- if (hasCe) {
    effectSiteExact(
      states = cbind(p_state_l1, p_state_l2, p_state_l3),
      lambda = cbind(at("lambda_1", infusionRows), at("lambda_2", infusionRows),
                     at("lambda_3", infusionRows)),
      infusion = cbind(p_coef_infusion_l1, p_coef_infusion_l2, p_coef_infusion_l3) * rate,
      bolusCoef = cbind(at("p_coef_bolus_l1", infusionRows), at("p_coef_bolus_l2", infusionRows),
                        at("p_coef_bolus_l3", infusionRows)),
      depots = depotSteps, ke0 = at("ke0", infusionRows), dt = dt)
  } else {
    rep(NA_real_, L)
  }

  if (plotRecovery)
  {
    # Time until the EFFECT SITE falls to the threshold if delivery stops now,
    # or the PLASMA for a drug with no effect site (ke0 = 0: the antibiotics,
    # whose threshold is the MIC).
    #
    # This used to look at plasma, "for reasons of speed", because the
    # effect-site states are not carried through the changes in PK.  They do not
    # need to be.  Once delivery stops, plasma is the three exponentials already
    # in hand,
    #     Cp(t) = sum_i p_i exp(-lambda_i t),
    # and the effect site, driven by that plasma from its present value Ce0, is
    #     Ce(t) = sum_i a_i exp(-lambda_i t) + (Ce0 - sum_i a_i) exp(-ke0 t),
    #     a_i   = p_i * ke0 / (ke0 - lambda_i),
    # which is exact, costs nothing, and uses the PK in force at that moment --
    # the same assumption the other two engines make.
    # (Claude Code, Claude Fable 5.1, 2026-10-05; verified against stopping
    # delivery in the simulation by tests/testthat/test-recovery-engines.R.)
    #
    # Drug still in a depot keeps being absorbed after "delivery stops" -- it
    # has already been given.  Draining a depot G at ka adds to the plasma
    #     sum_i b_i ka G (exp(-ka t) - exp(-lambda_i t)) / (lambda_i - ka),
    # so each lambda_i amplitude moves by -b_i ka G / (lambda_i - ka) and a new
    # term at ka carries the sum of those moves with the sign reversed (it is
    # zero at t = 0: the depot adds nothing to the plasma until it drains).
    # (Claude Code, 2026-10-07.)
    #
    # The eigenvalues in force change with time here, so the state set carries
    # a lambda per point as well as an amplitude per point; see
    # R/recoveryStates.R, which a metabolite fold then reads.
    lam <- cbind(lambda_1, lambda_2, lambda_3)
    P   <- cbind(p_state_l1, p_state_l2, p_state_l3)
    b   <- cbind(p_coef_bolus_l1, p_coef_bolus_l2, p_coef_bolus_l3)
    for (r in names(depot))
    {
      ka <- at(paste0("ka_", r), pkRows)
      # A sum of exponentials cannot carry lambda_i == ka, or ke0 == ka, exactly
      # (the term is then t exp(-ka t)); a relative nudge of 1e-6 moves the
      # answer by far less than anything plotted.
      near <- abs(cbind(lam, ke0) - ka) < 1e-9 * pmax(ka, 1e-12)
      ka <- ifelse(apply(near, 1, any), ka * (1 + 1e-6), ka)
      shift <- b * ka * depot[[r]] / (lam - ka)
      shift[!is.finite(shift)] <- 0
      P   <- cbind(P - shift, rowSums(shift))
      lam <- cbind(lam, ka)
      b   <- cbind(b, 0)
    }
    if (hasCe)
    {
      # getDrugPK() already keeps ke0 off its own set's eigenvalues; this is
      # the same guard for a parameter table built by other means.
      tie <- abs(lam - ke0) < 1e-10 * pmax(abs(lam), ke0)
      ke0 <- ifelse(apply(tie, 1, any), ke0 * (1 + 1e-8), ke0)
      a <- P * ke0 / (ke0 - lam)
      recoveryStates <- recoveryStateSet(timeLine, cbind(a, Ce - rowSums(a)), cbind(lam, ke0),
                                         pendingDoseTimes(givenAt, dose$Time, dose$Dose, timeLine))
    } else {
      recoveryStates <- recoveryStateSet(timeLine, P, lam,
                                         pendingDoseTimes(givenAt, dose$Time, dose$Dose, timeLine),
                                         horizon = recoveryHorizonPlasma(maximum))
    }
    recovery <- recoveryFromStates(recoveryStates, emerge)
  } else {
    recoveryStates <- NULL
    recovery <- rep(0, L)
  }

  # The peripheral concentrations, read off the disposition states with the
  # PK set in force at each point (the states are in its coordinates; the
  # depots' input is carried in them as an infusion is), and the amount still
  # in the depots; see R/compartments.R.
  plasmaStates <- cbind(p_state_l1, p_state_l2, p_state_l3)
  lambdas <- cbind(lambda_1, lambda_2, lambda_3)
  depotTotal <- if (length(depot) > 0) Reduce(`+`, depot) else rep(0, L)

  results <- data.frame(
    Time = timeLine,
    Cp = Cp,
    Ce = Ce,
    Recovery = recovery,
    C2 = peripheralConcentration(plasmaStates, lambdas, k21),
    C3 = peripheralConcentration(plasmaStates, lambdas, k31),
    Depot = depotTotal
  )
  attr(results, "recoveryStates") <- recoveryStates
  return(results)
}


#' The event in force at each time
#'
#' The row of `eventTimes` in force at each of `times`: of the rows at or
#' before it, the one of largest index (the last entered wins a tie), or 0
#' when there is none, which is what \code{advanceClosedForm1()} always read
#' (a which() over the events for every dose, and a pass over the time line
#' for every event).  Found for every time at once: an antiseizure
#' interaction's thousands of PK segments paid for those in the product of
#' the segments and the points (Carbon's fourth UI audit, 2026-11-15, C3).
#'
#' @param times the times, minutes
#' @param eventTimes the events' times, in the event table's order
#' @returns an integer per time: a row of the event table, or 0
#' @keywords internal
pkEventIndex <- function(times, eventTimes)
{
  o <- order(eventTimes, na.last = NA)
  # The largest row among the first k events in order of time
  latest <- cummax(o)
  k <- findInterval(times, eventTimes[o])
  out <- integer(length(times))
  out[k > 0] <- latest[k[k > 0]]
  out
}


#' Input from a draining depot to one disposition state over one step
#'
#' A depot holding \code{G} at the start of a step of length \code{dt} empties
#' into the central compartment at \code{ka G exp(-ka t)}.  A disposition state
#' with eigenvalue \code{lambda} and unit-bolus response 1 gains, over the step,
#' \code{ka G (exp(-ka dt) - exp(-lambda dt)) / (lambda - ka)}; the caller
#' multiplies by the state's bolus coefficient.  When \code{lambda} equals
#' \code{ka} the limit is \code{ka G dt exp(-ka dt)}.
#'
#' @param lambda,ka,G,dt vectors, one per step
#' @returns the gain per unit bolus coefficient, one per step
#' @keywords internal
depotInput <- function(lambda, ka, G, dt)
{
  d    <- lambda - ka
  same <- abs(d) < 1e-9 * pmax(abs(ka), 1e-12)
  out  <- ka * G * ifelse(same, dt * exp(-ka * dt),
                          (exp(-ka * dt) - exp(-lambda * dt)) / ifelse(same, 1, d))
  out[G == 0 | ka <= 0] <- 0
  out
}

#' The effect site of the event engine, exact over every step
#'
#' Over the step into point i the PK set in force (`infusionRows`) is fixed,
#' and each plasma state, in that set's coordinates, is
#'     s_j(tau) = B_j + (S_j - B_j) exp(-lambda_j tau)
#'                + sum_depots b_j ka G0 (exp(-ka tau) - exp(-lambda_j tau)) / (lambda_j - ka),
#' with S_j the state at point i - 1 (after its bolus, and after the change of
#' coordinates at an event), B_j the infusion's steady state and G0 the depot
#' at the step's start.  The effect site, dCe/dt = ke0 (Cp - Ce), answers a
#' plasma term exp(-mu tau) at the step's end with
#'     E(mu) = ke0 (exp(-mu dt) - exp(-ke0 dt)) / (ke0 - mu),
#' and a constant with E(0) = 1 - exp(-ke0 dt), so Ce is advanced exactly,
#' where calculateCe() interpolated the plasma between points (log-linearly
#' when falling, linearly when rising), which is exact for neither a sum of
#' exponentials nor a change of PK set.  The effect site is a concentration
#' and carries across an event unchanged.  (Claude Code, 2026-11-19, for the
#' physiology events, which bring every intravenous drug the sliders change
#' to this engine: calculateCe() was 0.8% off the matrix exponential for
#' propofol; tests/testthat/test-physiology-events.R.)
#'
#' @param states L x 3 plasma states (final, as the engine leaves them)
#' @param lambda,infusion,bolusCoef L x 3: over the step into each point, the
#'   eigenvalues, the infusion's steady-state amplitudes (p_coef_infusion x
#'   rate, the state an infusion approaches)
#'   and the bolus coefficients
#' @param depots list per route of `ka` and `Gstart` (per step)
#' @param ke0,dt per step
#' @returns Ce, length L, 0 at the first point
#' @keywords internal
effectSiteExact <- function(states, lambda, infusion, bolusCoef, depots, ke0, dt)
{
  L <- nrow(states)
  Ce <- numeric(L)
  if (L < 2) return(Ce)
  i <- 2:L
  k <- ke0[i]
  h <- dt[i]
  ek <- exp(-k * h)
  response <- function(mu) {
    d <- k - mu
    same <- abs(d) < 1e-9 * pmax(abs(k), 1e-12)
    k * ifelse(same, h * ek, (exp(-mu * h) - ek) / ifelse(same, 1, d))
  }
  inc <- numeric(L - 1)
  for (j in 1:3) {
    lam <- lambda[i, j]
    S <- states[i - 1L, j]
    B <- infusion[i, j]
    inc <- inc + B * (1 - ek) + (S - B) * response(lam)
    for (r in names(depots)) {
      ka <- depots[[r]]$ka[i]
      G0 <- depots[[r]]$Gstart[i]
      d <- lam - ka
      same <- abs(d) < 1e-9 * pmax(abs(ka), 1e-12)
      ka <- ifelse(same, ka * (1 + 1e-6), ka)
      term <- bolusCoef[i, j] * ka * G0 / (lam - ka) * (response(ka) - response(lam))
      term[G0 == 0 | !is.finite(term)] <- 0
      inc <- inc + term
    }
  }
  for (n in i) Ce[n] <- Ce[n - 1L] * ek[n - 1L] + inc[n - 1L]
  Ce
}
