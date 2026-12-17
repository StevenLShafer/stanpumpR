# Protamine as a clinical event for unfractionated heparin (Jia 2015).
#
# The event empties the CENTRAL compartment while the PERIPHERAL amount carries
# over, which is what the paper models (its Eqs 11-14), and the slow return of
# that peripheral heparin is the post-protamine rebound.  See the PROTAMINE
# section of R/drugs_heparin.R, neutralizeState() in R/convertState.R and the
# `neutralizeAt` header of R/advanceClosedForm1.R.
#
# THE REFERENCE SHARES NO CODE WITH THE PACKAGE'S PK.  It is the published
# two-compartment system written as rate equations for the AMOUNTS and advanced
# by a matrix exponential (Taylor series, scaling and squaring), with the
# central amount set to zero at each neutralisation time -- a different route
# to the answer from the engine's, which decomposes the system into exponential
# amplitudes (cube(), advanceState()) and converts them through
# neutralizeState().  The published values are used directly, so the reference
# does not read getDrugPK() either; every run is at adjustToFFM = FALSE so that
# the model's parameters are the published ones.
#
# (Claude Code, 2026-12-13, at the request of Steven L. Shafer, 2026-12-13:
# "Yes to protamine as a heparin event.  Love it.")

noEvents <- data.frame(Time = numeric(0), Event = character(0))

# exp(M) by scaling and squaring a Taylor series; M here is small and well
# scaled.  (The same device as tests/testthat/test-convertState.R, which is
# likewise independent of the package.)
expmTaylor <- function(M) {
  s <- max(0, ceiling(log2(max(abs(M)) * 4 + 1e-300)))
  A <- M / 2^s
  E <- term <- diag(nrow(M))
  for (k in 1:20) { term <- term %*% A / k; E <- E + term }
  for (i in seq_len(s)) E <- E %*% E
  E
}

# Jia 2015, Table 2, in minutes: CL 1.18 L/h, V1 3.04 L, Q 0.171 L/h, V2 8.01 L
HEP <- list(v1 = 3.04, v2 = 8.01, cl1 = 1.18 / 60, cl2 = 0.171 / 60)

# dA1/dt = -(k10 + k12) A1 + k21 A2 + rate ;  dA2/dt = k12 A1 - k21 A2.
# The third state carries the constant rate (it holds 1 and has no rate of its
# own), so one matrix exponential advances an infusion exactly.
hepM <- function(rate = 0) {
  k10 <- HEP$cl1 / HEP$v1
  k12 <- HEP$cl2 / HEP$v1
  k21 <- HEP$cl2 / HEP$v2
  rbind(cbind(matrix(c(-(k10 + k12), k12, k21, -k21), 2, 2), c(rate, 0)), 0)
}

# Plasma anti-IIa activity in IU/mL from the central amount in IU.
hepCp <- function(a1) a1 / HEP$v1 / 1000

#' The reference curve: amounts advanced between the run's breakpoints, with
#' the central compartment emptied at each neutralisation time.
#'
#' At an instant the order is the engine's: neutralise, then give the dose, so
#' a bolus at the moment of reversal survives it.
#' @param times output times, minutes
#' @param boluses list of list(time =, amount =) in IU
#' @param infusion NULL, or list(from =, to =, rate =) in IU/min
#' @param neutralize times at which the central compartment is emptied
referenceCp <- function(times, boluses = list(), infusion = NULL,
                        neutralize = numeric(0)) {
  marks <- c(0, times, neutralize, vapply(boluses, function(b) b$time, 0),
             if (!is.null(infusion)) c(infusion$from, infusion$to))
  breaks <- sort(unique(marks[marks >= 0]))
  rateAt <- function(t) {
    if (is.null(infusion) || t < infusion$from || t >= infusion$to) 0 else infusion$rate
  }
  isAt <- function(t, set) length(set) > 0 && any(abs(set - t) < 1e-9)
  x <- c(0, 0)
  out <- rep(NA_real_, length(times))
  for (i in seq_along(breaks)) {
    t <- breaks[i]
    if (i > 1) {
      dt <- t - breaks[i - 1]
      x <- as.vector(expmTaylor(hepM(rateAt(breaks[i - 1])) * dt) %*% c(x, 1))[1:2]
    }
    if (isAt(t, neutralize)) x[1] <- 0
    for (b in boluses) if (abs(b$time - t) < 1e-9) x[1] <- x[1] + b$amount
    out[abs(times - t) < 1e-9] <- hepCp(x[1])
  }
  out
}

# One heparin run at the published parameters, read at `times`.
heparinRun <- function(dose, ET, times, weight = 70, maximum = max(times) + 1) {
  withOutputTimes(times, {
    r <- simulateDrugsWithCovariates(dose, ET, weight, 170, 50, "male",
                                     maximum, TRUE,
                                     adjustToFFM = FALSE)$heparin
    w <- r$wide
    w$Plasma[match(times, w$Time)]
  })
}

iuPerKg <- function(time, perKg, weight = 70) {
  data.frame(Drug = "heparin", Time = time, Dose = perKg,
             Units = rep("IU/kg", length(time)), stringsAsFactors = FALSE)
}

protamine <- function(times) {
  data.frame(Time = times, Event = rep("Protamine", length(times)),
             stringsAsFactors = FALSE)
}


# ---------------------------------------------------------------------------
# The mechanism
# ---------------------------------------------------------------------------

test_that("heparin declares the protamine event and getDrugPK() carries it", {
  dd <- getDrugDefaultsGlobal()
  pk <- getDrugPK("heparin", 70, 170, 50, "male", dd[dd$Drug == "heparin", ])
  expect_equal(pk$pkEvents, c("default", "Protamine"))
  expect_equal(pk$neutralization$event, "Protamine")
  # The kinetics after neutralisation are the same kinetics: protamine changes
  # no parameter, it empties a compartment.
  for (p in c("v1", "v2", "cl1", "cl2", "k10", "k12", "k21", "lambda_1", "lambda_2"))
    expect_equal(pk$PK$Protamine[[p]], pk$PK$default[[p]], info = p)
  # And the event can be entered: the event table's validator reads the list in
  # inst/extdata/eventDefaults.csv.
  expect_true("Protamine" %in% getEventDefaults()$Event)
  expect_true(validateEventTableInput(protamine(120)))
})

test_that("neutralizeState() empties the centre and leaves the periphery", {
  dd <- getDrugDefaultsGlobal()
  set <- getDrugPK("heparin", 70, 170, 50, "male",
                   dd[dd$Drug == "heparin", ], adjustToFFM = FALSE)$PK$default
  # A state the engine could actually hold: the amplitudes 30 min after a bolus
  b <- c(set$p_coef_bolus_l1, set$p_coef_bolus_l2)
  lambda <- c(set$lambda_1, set$lambda_2)
  state <- c(26250 * b * exp(-lambda * 30), 0)
  # The amounts, computed here from the mode shapes rather than through
  # stateToAmount(): one unit of state j holds v1 in the centre and
  # v1 k12 / (k21 - lambda_j) in the periphery.
  amountOf <- function(s) c(
    HEP$v1 * sum(s[1:2]),
    HEP$v1 * (HEP$cl2 / HEP$v1) * sum(s[1:2] / ((HEP$cl2 / HEP$v2) - lambda)))
  before <- amountOf(state)
  after <- amountOf(neutralizeState(state, set))
  expect_equal(after[1], 0, tolerance = 1e-9)
  expect_equal(after[2], before[2], tolerance = 1e-9)
  # The peripheral amount is the one a matrix exponential gives at 30 min
  independent <- as.vector(expmTaylor(hepM() * 30) %*% c(26250, 0, 1))[1:2]
  expect_equal(before, independent, tolerance = 1e-8)
  # The third state is zero: a two-compartment set has only two.
  expect_equal(neutralizeState(state, set)[3], 0)
})


# ---------------------------------------------------------------------------
# Against the independent reference
# ---------------------------------------------------------------------------

test_that("a bolus then protamine matches a matrix exponential with a central reset", {
  tneu <- 120
  times <- c(1, 30, 60, 119, 119.5, 121, 150, 240, 480, 720, 1080, 1440)
  got <- heparinRun(iuPerKg(0, 375), protamine(tneu), times)
  want <- referenceCp(times, boluses = list(list(time = 0, amount = 375 * 70)),
                      neutralize = tneu)
  expect_equal(got, want, tolerance = 1e-6)
  # Plasma is zero at the instant of the event, and the rebound is real: by
  # eight hours the periphery has put back more than a fiftieth of what was
  # there at the end of bypass.
  instant <- heparinRun(iuPerKg(0, 375), protamine(tneu), c(tneu, tneu + 1e-3))
  expect_equal(instant[1], 0, tolerance = 1e-12)
  expect_gt(got[times == 480], got[times == 121])
})

test_that("an infusion running into protamine, and several doses, match the reference", {
  # The step into the event carries the infusion's drug: it is in the central
  # compartment and is neutralised with the rest, and the engine must not
  # re-add it in the segment after the event (the p_infusion zeroing at the
  # event point, advanceClosedForm1()).  The infusion therefore has to be
  # RUNNING at the reversal: an earlier version of this test stopped it at 60
  # minutes with the event at 90, so the increment the engine zeroes was zero
  # anyway and removing that line would have changed nothing (CodeRabbit on
  # PR #1317, 2026-12-14, reproduced).
  tneu <- 90
  dose <- data.frame(
    Drug = "heparin",
    Time = c(0, 0, 45, 150),
    Dose = c(375, 125, 1000, 0),
    Units = c("IU/kg", "IU/kg", "IU/hr", "IU/hr"),
    stringsAsFactors = FALSE)
  times <- c(5, 44, 46, 89, tneu, 91, 120, 149, 151, 300, 600, 900, 1200)
  got <- heparinRun(dose, protamine(tneu), times)
  want <- referenceCp(
    times,
    boluses = list(list(time = 0, amount = 375 * 70), list(time = 0, amount = 125 * 70)),
    infusion = list(from = 45, to = 150, rate = 1000 / 60),
    neutralize = tneu)
  expect_equal(got, want, tolerance = 1e-6)
  # The infusion is running at the reversal, and the step's own increment is
  # neutralised with the rest rather than landing after it
  expect_gt(got[times == 89], 1)
  expect_equal(got[times == tneu], 0, tolerance = 1e-12)
  # and it goes on filling the central compartment afterwards
  expect_gt(got[times == 91], got[times == tneu])
})

test_that("a protamine event at the run's last instant is not lost", {
  # runEngines() keeps only the events strictly before `maximum`, which is
  # right for a parameter switch and wrong for a reset; advanceClosedForm1()
  # applies it at the final point instead.
  tneu <- 120
  times <- c(60, 119.99, tneu)
  got <- heparinRun(iuPerKg(0, 375), protamine(tneu), times, maximum = tneu)
  want <- referenceCp(times, boluses = list(list(time = 0, amount = 375 * 70)),
                      neutralize = tneu)
  expect_equal(got, want, tolerance = 1e-6)
  expect_gt(got[times == 119.99], 1)
  expect_equal(got[times == tneu], 0, tolerance = 1e-12)
  # The same table on a longer plot agrees at every shared time
  longer <- heparinRun(iuPerKg(0, 375), protamine(tneu), times, maximum = tneu + 60)
  expect_equal(longer, got, tolerance = 1e-9)
  # A dose entered at that same instant: the reversal removes what was
  # CIRCULATING and keeps what is GIVEN there, which is the ordering the engine
  # documents (reversal, then the next dose).
  #
  # Written as that invariant and not as a number on purpose.  Whether a dose
  # at the plot's last instant is delivered at all is a separate rule, decided
  # for every drug on physiological grounds and not here: today none is (a
  # 100 IU/kg dose at 120 leaves the final point unchanged when the plot ends
  # at 120, and raises it from 3.56 to 5.86 IU/mL when the plot ends later),
  # and that is under revision.  Both readings satisfy the line below -- with
  # no dose delivered both sides are 0, with one delivered both sides are the
  # dose's own contribution -- so this test says what protamine does and stays
  # silent on what it does not own.
  withDose <- iuPerKg(c(0, tneu), c(375, 100))
  atEnd <- heparinRun(withDose, protamine(tneu), times, maximum = tneu)[times == tneu]
  noEvent <- heparinRun(withDose, noEvents, times, maximum = tneu)[times == tneu]
  circulating <- heparinRun(iuPerKg(0, 375), noEvents, times, maximum = tneu)[times == tneu]
  expect_equal(atEnd, noEvent - circulating, tolerance = 1e-9)
})

test_that("a dose given at the moment of reversal survives it", {
  # The engine reverses the bolus at the event instant and re-applies it in the
  # next segment, so the order is reversal, then the next dose.
  tneu <- 120
  dose <- iuPerKg(c(0, tneu), c(375, 100))
  times <- c(119.99, tneu, 121, 240)
  got <- heparinRun(dose, protamine(tneu), times)
  want <- referenceCp(times,
                      boluses = list(list(time = 0, amount = 375 * 70),
                                     list(time = tneu, amount = 100 * 70)),
                      neutralize = tneu)
  expect_equal(got, want, tolerance = 1e-6)
  # The re-dose is in the plasma, not lost to the reversal
  expect_equal(got[times == tneu], 100 * 70 / HEP$v1 / 1000, tolerance = 1e-9)
})

test_that("two protamine events each empty the compartment once", {
  times <- c(60, 119.99, 121, 200, 239.99, 241, 400, 900)
  got <- heparinRun(iuPerKg(0, 375), protamine(c(120, 240)), times)
  want <- referenceCp(times, boluses = list(list(time = 0, amount = 375 * 70)),
                      neutralize = c(120, 240))
  expect_equal(got, want, tolerance = 1e-6)
  # The second reversal takes away the rebound the first one left
  expect_gt(got[times == 239.99], got[times == 241])
})


# ---------------------------------------------------------------------------
# Jia's Figure 6: a longer protamine course controls the rebound better
# ---------------------------------------------------------------------------

test_that("a longer protamine course controls the rebound better (Jia's Figure 6)", {
  # Figure 6 simulates protamine 25 mg/h for 6 to 24 hours after bypass in a
  # typical individual and finds the 24-hour infusion controls the rebound
  # better than the 6-hour one.  stanpumpR's event is instantaneous, so a
  # course is entered as repeated events; the hourly spacing is ours, not the
  # paper's, and what is checked here is the paper's DIRECTION, not its
  # numbers, which depend on a protamine model stanpumpR does not have.
  tneu <- 2.04 * 60                       # neutralised 2.04 h after bypass starts
  dose <- iuPerKg(c(0, 0), c(375, 125))   # 375 IU/kg, then 125 IU/kg in the prime
  rebound <- function(hours) {
    ET <- protamine(tneu + 60 * (0:hours))
    end <- max(ET$Time)
    after <- end + c(1, seq(30, 24 * 60, by = 30))
    cp <- heparinRun(dose, ET, after)
    list(peak = max(cp), auc = sum(diff(after) * (head(cp, -1) + tail(cp, -1)) / 2))
  }
  courses <- lapply(c(0, 6, 12, 24), rebound)
  peaks <- vapply(courses, function(x) x$peak, 0)
  aucs <- vapply(courses, function(x) x$auc, 0)
  # Strictly falling in the length of the course, by both measures
  expect_true(all(diff(peaks) < 0))
  expect_true(all(diff(aucs) < 0))
  # And materially so: 24 hours of protamine leaves at most two thirds of the
  # rebound a single dose leaves
  expect_lt(peaks[4] / peaks[1], 2 / 3)
})

test_that("a single dose reproduces the rebound Jia reports", {
  # "The rebound peaked at 0.04 IU/mL 8 h after the end of CPB and stayed above
  # 0.02 IU/mL at 24 h" (Jia 2015, pp 7-8), for about 33,000 IU over a 2.04 h
  # bypass.  Here: 375 IU/kg and 125 IU/kg in a 70 kg patient (35,000 IU),
  # neutralised at 2.04 h.
  tneu <- 2.04 * 60
  times <- tneu + c(0, 60 * c(1, 4, 7, 8, 12, 24))
  cp <- heparinRun(iuPerKg(c(0, 0), c(375, 125)), protamine(tneu), times)
  names(cp) <- c("0", "1h", "4h", "7h", "8h", "12h", "24h")
  expect_equal(unname(cp["0"]), 0, tolerance = 1e-12)
  # Of the order of 0.04 IU/mL at 8 h, and still above 0.02 at 24 h
  expect_gt(unname(cp["8h"]), 0.03)
  expect_lt(unname(cp["8h"]), 0.05)
  expect_gt(unname(cp["24h"]), 0.02)
  # The peak is in the second half of the first day, not immediately
  expect_gt(unname(cp["8h"]), unname(cp["1h"]))
  expect_gt(unname(cp["8h"]), unname(cp["24h"]))
})


# ---------------------------------------------------------------------------
# What it must not change
# ---------------------------------------------------------------------------

test_that("a run with no protamine event is the run heparin always gave", {
  times <- c(1, 10, 60, 180, 600, 1440)
  dose <- iuPerKg(0, 375)
  plain <- heparinRun(dose, noEvents, times)
  # An event the drug does not name is filtered out, so the drug keeps the
  # single-set engine (advanceClosedForm0): identical, not merely close.
  other <- heparinRun(dose, data.frame(Time = 30, Event = "Induction",
                                       stringsAsFactors = FALSE), times)
  expect_identical(plain, other)
  want <- referenceCp(times, boluses = list(list(time = 0, amount = 375 * 70)))
  expect_equal(plain, want, tolerance = 1e-6)
})

test_that("the engine empties the compartment at the times given, not at an event's name", {
  # With physiology events in the same run the clinical name is carried forward
  # into every later segment's merged key (physiologyEventKey()), so a later
  # segment can be named "Protamine" without being one.  The engine matches the
  # neutralisation TIMES, so such a segment is not emptied again.
  dd <- getDrugDefaultsGlobal()
  pk <- getDrugPK("heparin", 70, 170, 50, "male", dd[dd$Drug == "heparin", ],
                  adjustToFFM = FALSE)
  dose <- data.frame(Drug = "heparin", Time = 0, Dose = 26250, Bolus = TRUE,
                     stringsAsFactors = FALSE)
  events <- data.frame(Time = c(0, 120, 300, 1440),
                       Event = c("default", "Protamine", "Protamine", "Protamine"),
                       stringsAsFactors = FALSE)
  run <- function(neutralizeAt)
    advanceClosedForm1(dose, events, pk$PK, 1440, FALSE, 0, neutralizeAt = neutralizeAt)
  once <- run(120)
  twice <- run(c(120, 300))
  cpAt <- function(r, t) approx(r$Time, r$Cp, t)$y
  # The repeated name at 300 minutes changes nothing on its own
  expect_gt(cpAt(once, 299), 0)
  expect_equal(cpAt(once, 301), cpAt(once, 299), tolerance = 0.05)
  # Asking for 300 as well does empty it there
  expect_equal(cpAt(twice, 300), 0, tolerance = 1e-12)
  expect_lt(cpAt(twice, 301), cpAt(once, 301))
  # And before the first reversal the two runs are the same
  expect_equal(cpAt(once, 60), cpAt(twice, 60), tolerance = 1e-12)
})

test_that("a neutralization block is refused where the engine cannot carry it", {
  # getDrugPK(model = ) takes a model's OUTPUT, as Single Paper Review passes it
  bad <- function(x) {
    base <- list(v1 = 3.04, v2 = 8.01, v3 = 1,
                 cl1 = 1.18 / 60, cl2 = 0.171 / 60, cl3 = 0)
    dd <- getDrugDefaultsGlobal()
    getDrugPK("heparin", 70, 170, 50, "male", dd[dd$Drug == "heparin", ],
              model = c(list(PK = list(default = base, Protamine = base),
                             tPeak = 0, MEAC = 0, typical = 0,
                             upperTypical = 0, lowerTypical = 0,
                             reference = "test"), x))
  }
  # A good block is accepted
  expect_equal(bad(list(neutralization = list(event = "Protamine")))$neutralization$event,
               "Protamine")
  # An event that is not one of the drug's own PK sets
  expect_error(bad(list(neutralization = list(event = "Reversal"))),
               "needs an 'event' naming one of the drug's own PK sets")
  # The default set is not a neutralisation event: it is in force from time 0
  expect_error(bad(list(neutralization = list(event = "default"))),
               "needs an 'event' naming one of the drug's own PK sets")
  # Nor a malformed block
  expect_error(bad(list(neutralization = list(event = c("a", "b")))),
               "needs an 'event' naming one of the drug's own PK sets")
  # Michaelis-Menten elimination is on another engine
  expect_error(
    bad(list(neutralization = list(event = "Protamine"),
             michaelisMenten = list(vmax = 1, km = 1))),
    "not available with a metabolite, parallel systems")
})

test_that("the peripheral compartment is untouched while plasma falls to zero", {
  # The sharpest check on neutralizeState(): the reset must empty the CENTRE
  # and leave the PERIPHERY, so the peripheral concentration the engine reports
  # (peripheralConcentration(), R/compartments.R, computed from the states and
  # k21) must be continuous across the event while plasma drops to zero.  Driven
  # at the engine, whose Cp and C2 are in IU/L (simCpCe() divides by 1000).
  dd <- getDrugDefaultsGlobal()
  pk <- getDrugPK("heparin", 70, 170, 50, "male", dd[dd$Drug == "heparin", ],
                  adjustToFFM = FALSE)
  dose <- data.frame(Drug = "heparin", Time = 0, Dose = 26250, Bolus = TRUE,
                     stringsAsFactors = FALSE)
  events <- data.frame(Time = c(0, 120, 600),
                       Event = c("default", "Protamine", "Protamine"),
                       stringsAsFactors = FALSE)
  r <- advanceClosedForm1(dose, events, pk$PK, 600, FALSE, 0, neutralizeAt = 120)
  before <- which(abs(r$Time - 119.99) < 1e-9)
  at <- which(abs(r$Time - 120) < 1e-9)
  expect_length(before, 1)
  expect_length(at, 1)
  # Plasma gone, the periphery carried across (0.01 min of ordinary transfer
  # separates the two points, so this is continuity, not equality)
  expect_gt(r$Cp[before], 1000)
  expect_equal(r$Cp[at], 0, tolerance = 1e-9)
  expect_equal(r$C2[at], r$C2[before], tolerance = 1e-3)
  # And the peripheral amount is the one a matrix exponential gives
  independent <- as.vector(expmTaylor(hepM() * 120) %*% c(26250, 0, 1))[2]
  expect_equal(r$C2[at], independent / HEP$v2, tolerance = 1e-4)
})

test_that("a protamine event at time 0 changes nothing", {
  # There is nothing to neutralise before the first dose, and a dose given at
  # the same instant survives the reversal, so the event is a no-op at time 0 --
  # pinned so that a later change to the engine's first segment does not alter
  # it silently.
  times <- c(1, 30, 120, 480)
  dose <- iuPerKg(0, 375)
  expect_identical(heparinRun(dose, protamine(0), times),
                   heparinRun(dose, noEvents, times))
})

test_that("a neutralization block that is not a list is refused", {
  base <- list(v1 = 3.04, v2 = 8.01, v3 = 1,
               cl1 = 1.18 / 60, cl2 = 0.171 / 60, cl3 = 0)
  dd <- getDrugDefaultsGlobal()
  expect_error(
    getDrugPK("heparin", 70, 170, 50, "male", dd[dd$Drug == "heparin", ],
              model = list(PK = list(default = base, Protamine = base),
                           tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0,
                           lowerTypical = 0, reference = "test",
                           neutralization = "Protamine")),
    "needs an 'event' naming one of the drug's own PK sets")
})
