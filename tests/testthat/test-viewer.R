# The Visualizer (3D viewer): the run file's test
#
# Author:    Dr Charles Minto
# Assisted by: Claude.ai (Anthropic)
# Extended for stanpumpR's pipeline by Claude Code (Anthropic), 2026-11-05.
#
# Copyright (c) 2026 Charles Minto and Thomas Schnider
#
# Permission is hereby granted, free of charge, to any person obtaining a copy
# of this software and associated documentation files (the "Software"), to deal
# in the Software without restriction, including without limitation the rights
# to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
# copies of the Software, and to permit persons to whom the Software is
# furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included in all
# copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
# OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.
#
# viewerRun() reads the simulation's $wide (Plasma, Effect Site),
# $compartments (V2, V3, Depot), $tci$rates and $DT by name; if they change
# it draws a wrong picture rather than failing, so this test fails instead.
# The drug given is checked against the doses themselves, and the drug
# eliminated (given less the drug in the body) against an independent
# integral of CL1 x Cp, for the linear drugs where that is the elimination.

NO_EVENTS <- data.frame(Time = double(), Event = character())

# As the app does it: the plot's simulation (processdoseTable(), as drugs()
# runs it), then the drug's entry from it, re-solved with the plot's own PK
# only where its points are too far apart (viewerPlotEntry()).
plotSimulation <- function(doses, maximum, minimum = 0) {
  doses$Drug <- as.character(doses$Drug)
  doses$Units <- as.character(doses$Units)
  D <- recalculatePK(NULL, getDrugDefaultsGlobal(), doses,
                     age = 40, weight = 70, height = 170, sex = "male")
  processdoseTable(doses, NO_EVENTS, D, maximum, FALSE, plotMinimum = minimum)
}
viewerEntry <- function(doses, maximum, minimum = 0, drug = doses$Drug[1]) {
  doses$Drug <- as.character(doses$Drug)
  doses$Units <- as.character(doses$Units)
  plot <- plotSimulation(doses, maximum, minimum)
  viewerPlotEntry(drug, plot[[drug]], doses, NO_EVENTS, plot, minimum, maximum)
}
vr <- function(doses, maximum, minimum = 0) {
  viewerRun(viewerEntry(doses, maximum, minimum), minimum, maximum)
}

# Eliminated as the viewer computes it (given less the drug in the body), and
# as CL1 x Cp integrated by the trapezoid, at the end of the run.
eliminated <- function(r) {
  n <- length(r$t)
  body <- r$amountScale * (r$cp[n] * r$pk$v1 + (if (is.null(r$c2)) 0 else r$c2[n] * r$pk$v2) +
          (if (is.null(r$c3)) 0 else r$c3[n] * r$pk$v3))
  c(viewer = r$given[n] - body,
    integral = r$amountScale * r$pk$cl1 * sum((r$cp[-1] + r$cp[-n]) / 2 * diff(r$t) / 60))
}

TOL <- 1e-3

test_that("propofol TCI-E: every series is there and the drug adds up", {
  doses <- data.frame(Drug = "propofol", Time = c(0, 20, 40), Dose = c(3, 4, 2),
                      Units = "Effect site target")
  r <- vr(doses, 60)
  expect_equal(r$version, 2)
  expect_false(is.null(r$ce))
  expect_false(is.null(r$c2))
  expect_false(is.null(r$c3))
  expect_true(r$inputKnown)
  for (k in c("cp", "ce", "c2", "c3", "rate", "target", "mode", "given"))
    expect_length(r[[k]], length(r$t))
  expect_equal(r$mode[1], "effect")
  expect_gt(r$rate[1], 0)
  # The pump is running or it is off: no rate of round-off, which the viewer
  # drew as an arrow labelled "Pump 9.41e-13 mg/min" (TCI_RATE_ROUNDOFF,
  # tciDisplay(); 2026-11-20).
  expect_true(all(r$rate == 0 | r$rate >= TCI_RATE_ROUNDOFF * max(r$rate)))
  # Given is the TCI pump's own schedule, integrated.
  n <- length(r$t)
  expect_equal(r$given[n], sum(r$rate[-n] * diff(r$t) / 60), tolerance = 1e-9)
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / r$given[n], TOL)
})

test_that("a manual infusion takes over from TCI at 7 mg/min", {
  doses <- data.frame(Drug = "propofol", Time = c(0, 20), Dose = c(3, 6),
                      Units = c("Effect site target", "mg/kg/hr"))
  r <- vr(doses, 40)
  after <- r$t >= 1200
  expect_true(all(r$mode[after] == "manual"))
  expect_true(all(abs(r$rate[after] - 7) < 1e-9))
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / utils::tail(r$given, 1), TOL)
})

test_that("boluses and an infusion add up to the doses", {
  doses <- data.frame(Drug = "fentanyl", Time = c(0, 0, 30), Dose = c(100, 1, 50),
                      Units = c("mcg", "mcg/kg/hr", "mcg"))
  r <- vr(doses, 60)
  expect_length(r$boluses, 2)
  expect_equal(utils::tail(r$given, 1), 100 + 70 + 50, tolerance = 1e-9)
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / 220, TOL)
})

test_that("the run spans the plot's window, Min time to Max time", {
  doses <- data.frame(Drug = "propofol", Time = c(0, 0), Dose = c(2, 100),
                      Units = c("mg/kg", "mcg/kg/min"))
  r <- vr(doses, 780)
  expect_equal(r$t[1], 0)
  expect_equal(utils::tail(r$t, 1), 46800)
  expect_true(all(diff(r$t) > 0))
  expect_lte(length(r$t), VIEWER_MAX_TIMES + 2)

  # From Min time: the drug given before the window is already counted, and
  # the bolus at 0 is not shown as an event inside it.
  w <- vr(doses, 120, minimum = 30)
  expect_equal(w$t[1], 1800)
  expect_equal(utils::tail(w$t, 1), 7200)
  expect_equal(w$given[1], 140 + 7 * 30, tolerance = 1e-9)
  expect_length(w$boluses, 0)
  # The same solution as a run from 0, sampled in the window.
  full <- vr(doses, 120)
  expect_equal(w$cp, stats::approx(full$t, full$cp, w$t)$y, tolerance = 1e-6)
})

test_that("an oral dose enters through the depot and adds up", {
  doses <- data.frame(Drug = "morphine", Time = 0, Dose = 10, Units = "mg PO tablet")
  r <- vr(doses, 240)
  P <- getDrugPK("morphine", 70, 170, 40, "male", getDrugDefaults("morphine"))$PK[[1]]
  n <- length(r$t)
  expect_false(is.null(r$depot))
  expect_true(r$inputKnown)
  # Absorbed plus still in the depot is the bioavailable dose, after the lag.
  after <- r$t / 60 > P$tlag_PO + 0.1
  expect_equal(r$absorbed[after] + r$depot[after],
               rep(10 * P$bioavailability_PO, sum(after)), tolerance = 1e-3)
  # No intravenous rate, and the given is what was absorbed.
  expect_true(all(r$rate == 0))
  expect_equal(r$given, r$absorbed)
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / r$given[n], 5e-3)
})

test_that("scheduled intravenous doses count every repeat", {
  doses <- data.frame(Drug = "morphine", Time = 0, Dose = 4, Units = "mg q4h")
  r <- vr(doses, 600)
  expect_equal(utils::tail(r$given, 1), 4 * 3, tolerance = 1e-9)   # 0, 240, 480 min
  expect_length(r$boluses, 3)
})

test_that("a saturable drug: given is the doses, eliminated never falls", {
  doses <- data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg")
  r <- vr(doses, 240)
  expect_true(r$inputKnown)
  # 1000 mg of phenytoin sodium enters as the acid (saltFactor$IV).
  salt <- getDrugPK("phenytoin", 70, 170, 40, "male",
                    getDrugDefaults("phenytoin"))$michaelisMenten$saltFactor$IV
  expect_equal(utils::tail(r$given, 1), 1000 * salt, tolerance = 1e-9)
  body <- r$cp * r$pk$v1 + (if (is.null(r$c2)) 0 else r$c2 * r$pk$v2)
  elim <- r$given - body
  expect_gte(min(elim), -1e-6 * 1000)
  expect_gte(min(diff(elim)), -1e-6 * 1000)
})

test_that("drugs the viewer cannot draw say why", {
  D <- recalculatePK(NULL, getDrugDefaultsGlobal(),
                     data.frame(Drug = c("ketorolac", "fluindione", "mannitol"), Time = 0,
                                Dose = c(30, 20, 50), Units = c("mg", "mg PO", "g")),
                     age = 40, weight = 70, height = 170, sex = "male")
  expect_match(viewerProblem(D$ketorolac), "separate systems")
  expect_match(viewerProblem(D$fluindione), "INR")
  expect_match(viewerProblem(D$mannitol), "osmolality")
  expect_match(viewerProblem(NULL), "no simulation")
  expect_null(viewerProblem(recalculatePK(NULL, getDrugDefaultsGlobal(),
    data.frame(Drug = "propofol", Time = 0, Dose = 1, Units = "mg/kg"),
    age = 40, weight = 70, height = 170, sex = "male")$propofol))
})

test_that("meloxicam is drawn while its doses reach one fit, and refused when they reach both", {
  # Meloxicam's oral fit takes only oral doses and its intravenous fit
  # (ANJESO) only intravenous ones (R/drugs_meloxicam.R), so one route's doses
  # run one ordinary system: the run takes that system's volumes and
  # clearances, and its drug adds up.
  M <- getDrugPK("meloxicam", 70, 170, 40, "male", getDrugDefaults("meloxicam"))
  oral <- M$PK[[1]]
  iv <- M$parallelSystems[[1]]$PK[[1]]

  r <- vr(data.frame(Drug = "meloxicam", Time = 0, Dose = 15, Units = "mg PO"), 24 * 60)
  expect_equal(r$pk$v1, oral$v1)
  expect_equal(r$pk$cl1, oral$cl1)
  expect_null(r$c3)                      # the oral fit has two compartments
  expect_false(is.null(r$depot))
  expect_true(r$inputKnown)
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / utils::tail(r$given, 1), 5e-3)

  # Scheduled oral doses are oral doses too.
  expect_null(viewerProblem(viewerEntry(
    data.frame(Drug = "meloxicam", Time = 0, Dose = 7.5, Units = "mg PO bid"), 24 * 60)))

  r <- vr(data.frame(Drug = "meloxicam", Time = 0, Dose = 30, Units = "mg"), 12 * 60)
  expect_equal(r$pk$v1, iv$v1)
  expect_equal(r$pk$v3, iv$v3)
  expect_false(is.null(r$c3))            # ANJESO's fit has three
  expect_null(r$depot)
  expect_equal(utils::tail(r$given, 1), 30, tolerance = 1e-9)
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / 30, 5e-3)
  # The run's plasma concentration is the plot's.
  plot <- plotSimulation(data.frame(Drug = "meloxicam", Time = 0, Dose = 30, Units = "mg"), 12 * 60)
  w <- plot$meloxicam$wide
  expect_equal(stats::approx(r$t / 60, r$cp, w$Time[w$Time > 1])$y,
               w$Plasma[w$Time > 1], tolerance = 1e-6)

  both <- data.frame(Drug = "meloxicam", Time = c(0, 60), Dose = c(15, 30), Units = c("mg PO", "mg"))
  plot <- plotSimulation(both, 12 * 60)
  expect_match(viewerProblem(plot$meloxicam), "oral and intravenous meloxicam")
  # A route's doses all set to 0 reach no system.
  zero <- data.frame(Drug = "meloxicam", Time = c(0, 60), Dose = c(15, 0), Units = c("mg PO", "mg"))
  expect_null(viewerProblem(plotSimulation(zero, 12 * 60)$meloxicam))
  # Ketorolac's enantiomers both take every dose.
  k <- plotSimulation(data.frame(Drug = "ketorolac", Time = 0, Dose = 30, Units = "mg"), 600)
  expect_match(viewerProblem(k$ketorolac), "separate systems")
})

test_that("a target and a manual infusion at one time: the target wins", {
  # R/tci.R: when both are entered at the same time the target wins, and the
  # simulator zeroes the manual infusion (test-tci.R). The run must say TCI,
  # with its target, as its pump rate already does.
  both <- data.frame(Drug = "propofol", Time = c(0, 0), Dose = c(100, 3),
                     Units = c("mcg/kg/min", "Effect site target"))
  alone <- data.frame(Drug = "propofol", Time = 0, Dose = 3, Units = "Effect site target")
  r <- vr(both, 30)
  a <- vr(alone, 30)
  expect_true(all(r$mode == "effect"))
  expect_true(all(r$target == 3))
  expect_equal(r$rate, a$rate)
  expect_equal(r$given, a$given)
})

test_that("the plot's own points are used when they are close enough", {
  doses <- data.frame(Drug = "fentanyl", Time = 0, Dose = 100, Units = "mcg")
  plot <- plotSimulation(doses, 60)
  # The plot's time line has gaps of minutes: too coarse, so re-solved.
  expect_false(viewerGridFine(plot$fentanyl, 0, 60))
  expect_true(viewerEntry(doses, 60)$viewerResolved)
  # A plot dense enough is used as it is, nothing re-solved, and the run is
  # the plot's own numbers.
  fine <- viewerEntry(doses, 60)
  fine$viewerResolved <- NULL
  expect_true(viewerGridFine(fine, 0, 60))
  e <- viewerPlotEntry("fentanyl", fine, doses, NO_EVENTS, list(fentanyl = fine), 0, 60)
  expect_false(e$viewerResolved)
  expect_identical(e$wide, fine$wide)
})

test_that("an ACT drug is drawn as the anti-Xa activity its ACT comes from", {
  doses <- data.frame(Drug = "heparinCPB", Time = 0, Dose = 30000, Units = "IU")
  plot <- plotSimulation(doses, 120)
  r <- vr(doses, 120)
  expect_equal(r$units$conc, "IU/mL")
  expect_equal(r$units$amount, "IU")
  expect_equal(r$amountScale, 1000)
  expect_false(is.null(r$c2))
  # The plot's ACT, put back through its Emax link, is the run's activity.
  act <- plot$heparinCPB$act
  w <- plot$heparinCPB$wide
  w <- w[w$Time > 1 & w$Time < 119, ]
  x <- w$Plasma - act$act0
  cp <- act$c50 * x / (act$emax - x)
  expect_equal(stats::approx(r$t / 60, r$cp, w$Time)$y, cp, tolerance = 1e-3)
  # The drug given is the dose, in IU, and the body holds what the
  # concentrations and volumes say.
  expect_equal(utils::tail(r$given, 1), 30000, tolerance = 1e-9)
  n <- length(r$t)
  body <- r$amountScale * (r$cp[n] * r$pk$v1 + r$c2[n] * r$pk$v2)
  expect_gt(body, 0)
  expect_lt(body, 30000)
})

test_that("drugs in IU, U and mmol: the amounts are in IU, U and mmol", {
  r <- vr(data.frame(Drug = "heparin", Time = 0, Dose = 5000, Units = "IU"), 60)
  expect_equal(r$units$amount, "IU")
  expect_equal(utils::tail(r$given, 1), 5000, tolerance = 1e-9)
  e <- eliminated(r)
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / 5000, 1e-3)
  v <- vr(data.frame(Drug = "vasopressin", Time = 0, Dose = 0.04, Units = "U/min"), 60)
  expect_equal(v$units$amount, "U")
  expect_equal(utils::tail(v$given, 1), 0.04 * 60, tolerance = 1e-9)
  # The vasopressin in the body, in U, is its concentration (mcU/mL = mU/L)
  # times the volume, over 1000.
  n <- length(v$t)
  expect_equal(v$amountScale, 1e-3)
  expect_lt(v$amountScale * v$cp[n] * v$pk$v1, 0.04 * 60)
  # Calcium is dosed as a salt: drawn, with the drug given unknown.
  ca <- vr(data.frame(Drug = "calcium", Time = 0, Dose = 1, Units = "g chloride"), 60)
  expect_equal(ca$units$conc, "mmol/L")
  expect_false(ca$inputKnown)
  expect_null(ca$given)
})

test_that("phenytoin sodium IV: the salt's mass is not counted as eliminated", {
  # advanceMichaelisMenten() enters an IV dose of the sodium salt as the acid,
  # x saltFactor$IV; the drug given must be on the same basis.
  doses <- data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg")
  r <- vr(doses, 60)
  salt <- getDrugPK("phenytoin", 70, 170, 40, "male",
                    getDrugDefaults("phenytoin"))$michaelisMenten$saltFactor$IV
  expect_lt(salt, 1)
  expect_true(r$inputKnown)
  expect_equal(r$given[1], 1000 * salt, tolerance = 1e-9)
  body0 <- r$amountScale * (r$cp[1] * r$pk$v1 + (if (is.null(r$c2)) 0 else r$c2[1] * r$pk$v2))
  # At the dose, nothing is eliminated yet.
  expect_lt(abs(r$given[1] - body0) / r$given[1], 1e-3)
})

test_that("fosphenytoin (mg PE): the prodrug being converted leaves the drug given unknown", {
  # A PE dose waits in a conversion compartment that is neither the body nor
  # the Depot column, so the viewer cannot balance it; it says so instead of
  # showing the whole dose as eliminated.
  doses <- data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg PE")
  r <- vr(doses, 60)
  expect_false(r$inputKnown)
  expect_null(r$given)
})

# Gemini's audit of 293e168 (2026-11-06): each case reproduced before the fix.

test_that("heparinCPB's height scale is the anti-Xa activity its typical ACT stands for", {
  r <- vr(data.frame(Drug = "heparinCPB", Time = 0, Dose = 30000, Units = "IU"), 120)
  act <- getDrugPK("heparinCPB", 70, 170, 40, "male", getDrugDefaults("heparinCPB"))$act
  # Not the ACT in seconds (480 before the fix).
  expect_lt(r$typical, 20)
  expect_equal(act$act0 + act$emax * r$typical / (act$c50 + r$typical),
               getDrugDefaults("heparinCPB")$Typical, tolerance = 1e-9)
})

test_that("a target with a manual infusion and a bolus at one time: the pump is the TCI's", {
  doses <- data.frame(Drug = "propofol", Time = 0, Dose = c(200, 100, 2),
                      Units = c("mg", "mcg/kg/min", "Effect site target"))
  r <- vr(doses, 40)
  e <- eliminated(r)
  # The manual 7 mg/min ran for the controller's first, zero-rate step before.
  expect_lt(abs(e[["viewer"]] - e[["integral"]]) / utils::tail(r$given, 1), 1e-3)
})

test_that("target rows entered out of time order are read in time order", {
  doses <- data.frame(Drug = "propofol", Time = c(20, 0), Dose = c(4, 2),
                      Units = c("Effect site target", "Plasma target"))
  r <- vr(doses, 40)
  at30 <- which(r$t == 1800)
  expect_equal(r$mode[at30], "effect")
  expect_equal(r$target[at30], 4)
  expect_equal(r$mode[which(r$t == 600)], "plasma")
})

test_that("a rate into a tissue depot leaves the drug given unknown", {
  r <- vr(data.frame(Drug = "ropivacaine", Time = 0, Dose = 20, Units = "mg/hr RA"), 120)
  expect_false(r$inputKnown)
})

test_that("GHB's peripheral compartment has the engine's volume, not a placeholder", {
  units <- getDrugDefaults("GHB")$Units[[1]][1]
  r <- vr(data.frame(Drug = "GHB", Time = 0, Dose = 2, Units = units), 240)
  mm <- getDrugPK("GHB", 70, 170, 40, "male", getDrugDefaults("GHB"))$michaelisMenten
  expect_equal(r$pk$v2, r$pk$v1 * mm$k23 / mm$k32)
  expect_false(is.null(r$c2))
})

test_that("a bolus at Max time is not counted: the simulation has not taken it in", {
  r <- vr(data.frame(Drug = "propofol", Time = c(0, 60), Dose = c(100, 50), Units = "mg"), 60)
  expect_equal(utils::tail(r$given, 1), 100, tolerance = 1e-9)
  expect_length(r$boluses, 1)
})

test_that("a metabolite also formed from a parent in the table is drawn as the plot draws it", {
  doses <- data.frame(Drug = c("morphine", "codeine"), Time = 0, Dose = c(5, 60),
                      Units = c("mg", "mg PO tablet"))
  plot <- plotSimulation(doses, 240)
  r <- vr(doses, 240)
  w <- plot$morphine$wide
  w <- w[w$Time > 1 & w$Time < 239, ]
  expect_equal(stats::approx(r$t / 60, r$cp, w$Time)$y, w$Plasma, tolerance = 1e-3)
  # Its input includes what codeine forms, which the dose rows do not show.
  expect_false(r$inputKnown)
})

# ChatGPT's audit of ff7e2f0 (2026-11-06).

test_that("fosphenytoin (mg PE) is not drawn as phenytoin entering V1", {
  # The prodrug goes to a conversion compartment (advanceMichaelisMenten()),
  # so it is neither a bolus nor a pump rate into V1.
  r <- vr(data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg PE"), 60)
  expect_length(r$boluses, 0)
  expect_true(all(r$rate == 0))
  r <- vr(data.frame(Drug = "phenytoin", Time = 0, Dose = 50, Units = "mg PE/min"), 30)
  expect_true(all(r$rate == 0))
  expect_false(r$inputKnown)
  # Plain phenytoin sodium is still a bolus, after its salt factor.
  r <- vr(data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg"), 60)
  expect_length(r$boluses, 1)
})

test_that("a saturable drug says its elimination is not CL1 x Cp; a linear one that it is", {
  expect_false(vr(data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg PE"), 60)$eliminationLinear)
  expect_true(vr(data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg"), 30)$eliminationLinear)
})

test_that("a drug with no effect site sends no ce at all, not an empty array", {
  # Most of the library is plasma only (tPeak 0), so ce is NULL, and the
  # viewer's own check refuses a run whose ce is an array shorter than t:
  # "This run cannot be shown. ce must be an array as long as t (7201)."
  # From PR #1353 (2026-12-16) `concScale * ce` turned that NULL into
  # numeric(0), which jsonlite writes as [], and the Visualizer refused every
  # such drug until Carl Peck reported it on 2026-12-20.  A NULL is written
  # as null, which the check passes over.
  for (doses in list(data.frame(Drug = "irbesartan", Time = 0, Dose = 75, Units = "mg PO"),
                     data.frame(Drug = "rosuvastatin", Time = 0, Dose = 5, Units = "mg PO qd"),
                     data.frame(Drug = "tamsulosin", Time = 0, Dose = 0.4, Units = "mg PO"))) {
    r <- vr(doses, 720)
    expect_null(r$ce)
    expect_false(is.null(r$cp))
  }
  # And the drugs that have one still carry it, at the run's own length.
  r <- vr(data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg"), 30)
  expect_length(r$ce, length(r$t))
})

test_that("viewerActActivity() refuses what is not one finite number", {
  act <- list(act0 = 116, emax = 720, c50 = 3.49)
  for (x in list("480", NULL, c(480, 500), NA_real_, Inf, -Inf, 116, 836))
    expect_identical(viewerActActivity(x, act), 0)
  expect_gt(viewerActActivity(480, act), 0)
})

# The inhaled anesthetics (Shafer, 2026-11-09): the agent's partial pressure in
# the breathing circuit, the lungs, the vessel-rich group (the effect site),
# the muscle and the fat group, drawn in the 2D view (tools/viewer/src/gas.js).
# The run is the gas engine's own states for the plot, as gasDrugEntries()
# keeps them; the viewer reads every flow off the amounts, so the amounts must
# be right: capacity x partial pressure, and the agent delivered.
gasPlot <- function(rows, maximum, ...) {
  DT <- data.frame(Drug = vapply(rows, `[[`, "", 1), Time = as.numeric(vapply(rows, `[[`, "", 2)),
                   Dose = as.numeric(vapply(rows, `[[`, "", 3)), Units = vapply(rows, `[[`, "", 4),
                   stringsAsFactors = FALSE)
  # The engine as simulateGases() calls it for the app; ... sets its circuit
  # or resolution.
  gasDrugEntries(advanceClosedFormGas(DT[, c("Time", "Drug", "Dose")], weight = 70, age = 50,
                                      maximum = maximum, ...), DT, maximum = maximum, age = 50)
}
WASHIN <- list(c("oxygen", "0", "6", "L/min"), c("sevoflurane", "0", "2", "%"),
               c("ventilation", "0", "6", "L/min"), c("oxygen", "15", "1", "L/min"))

test_that("an inhaled anesthetic can be drawn; oxygen and the summed MAC cannot", {
  E <- gasPlot(WASHIN, 60)
  expect_null(viewerProblem(E$sevoflurane))
  expect_match(viewerProblem(E$oxygen), "not oxygen or the summed MAC")
  expect_match(viewerProblem(E$MAC), "not oxygen or the summed MAC")
  expect_error(viewerGasRun(E$oxygen, 0, 60), "not oxygen")
})

test_that("a gas run holds the plot's partial pressures, and its capacities are volume x partition", {
  E <- gasPlot(WASHIN, 60)
  r <- viewerGasRun(E$sevoflurane, 0, 60, category = "Inhaled anesthetics")
  expect_equal(r$kind, "gas")
  expect_equal(range(r$t), c(0, 3600))
  # The plot's own: the VRG is its "Effect Site"; the lungs are the engine's
  # alveolar tension, of which the plotted end-tidal line is 90% with 10% of
  # the inspired gas (gasEndTidalShown(), 2026-12-01).
  res <- E$sevoflurane$results
  tt <- c(5, 15, 30, 59.5)
  plotted <- function(site) stats::approx(res$Time[res$Site == site], res$Y[res$Site == site], tt)$y
  atRun <- function(v) stats::approx(r$t / 60, v, tt)$y
  d <- GAS_CO2_ALVEOLAR_DEAD_SPACE
  expect_equal((1 - d) * atRun(r$p$lungs) + d * atRun(r$p$circuit), plotted("Plasma"), tolerance = 1e-6)
  expect_equal(atRun(r$p$vrg), plotted("Effect Site"), tolerance = 1e-9)
  # The ideal circuit: no volume, and what is inspired is the fresh gas but
  # for the little rebreathed while the fresh gas flow (6 L/min) is short of
  # minute ventilation (6 L/min) plus the uptake.
  expect_equal(r$circuit, "ideal")
  expect_equal(r$capacity$circuit, 0)
  expect_gt(r$p$circuit[r$t == 600], 1.99)
  expect_lte(r$p$circuit[r$t == 600], 2)
  body <- getGasBody(70)
  props <- getGasProperties()
  sevo <- props[props$gas == "sevoflurane", ]
  expect_equal(unlist(r$capacity[c("lungs", "vrg", "mg", "fg")]),
               c(lungs = body$V_alveolar, vrg = body$V_brain * sevo$tg_brain,
                 mg = body$V_muscle * sevo$tg_muscle, fg = body$V_fat * sevo$tg_fat))
  expect_equal(r$mac, macForAge(sevo$MAC40, 50))
  # mL of vapour at the machine per L of capacity and % (gasMachineLitres())
  expect_equal(r$amountScale, 10 * gasMachineLitres(getGasBody(70)))
  expect_equal(r$amountScale, 8.867, tolerance = 1e-4)
  # The settings in force, and the agent delivered: 6 L/min of 2% for 15 min,
  # then 1 L/min, is 10 x (6 x 2 x 15 + 1 x 2 x 45) = 2700 mL of vapour, as a
  # clinician reckons it: the flow and the delivered agent are the machine's,
  # whatever the engine makes of the fresh gas in the lungs (2026-11-28).
  expect_equal(r$freshFlow[r$t == 600], 6)
  expect_equal(r$freshFlow[r$t == 1200], 1)
  expect_equal(unique(r$fresh), 2)
  expect_equal(unique(r$ventilation), 6)
  # (2,755 mL since 2026-12-02: the vaporizer adds its vapour to the
  # flowmeters' flow, so 2% of 6/0.98 and of 1/0.98 L/min)
  expect_equal(tail(r$delivered, 1), 2700 / 0.98, tolerance = 1e-9)
})

test_that("the agent adds up: nothing is vented that was not delivered, and each tissue takes what its blood brings", {
  for (scenario in list(WASHIN,
                        list(c("oxygen", "0", "2", "L/min"), c("sevoflurane", "0", "2", "%"),
                             c("ventilation", "0", "6", "L/min"), c("sevoflurane", "120", "0", "%"),
                             c("oxygen", "120", "8", "L/min")))) {
    maximum <- if (length(scenario) == 4) 60 else 240
    # A fine engine grid, so the midpoint comparison below is a fair one.
    E <- gasPlot(scenario, maximum, resolution = 4801)
    r <- viewerGasRun(E$sevoflurane, 0, maximum)
    amount <- function(k) r$amountScale * r$capacity[[k]] * r$p[[k]]
    held <- Reduce(`+`, lapply(names(r$capacity), amount))
    dt <- diff(r$t) / 60
    # What the viewer draws as vented never runs backwards.
    expect_gte(min(diff(r$delivered - held) / dt), 0)
    # Into each tissue, from its amount (what the viewer draws), against the
    # perfusion-limited uptake the engine solves, Q_t lambda_b (P_lungs - P_t).
    # The amounts give the exact uptake over each of the engine's steps; the
    # midpoint pressures only approximate it, and badly in the first minutes
    # after a change, when end-tidal moves on a time constant of about 20 s
    # within the app's steps of 6 to 24 s. So the two are compared on a finer
    # grid, and where it is quiet.
    body <- getGasBody(70)
    props <- getGasProperties()
    lb <- props$lambda_blood[props$gas == "sevoflurane"]
    n <- length(r$t)
    mid <- function(v) (v[-1] + v[-n]) / 2
    changes <- as.numeric(vapply(scenario, `[[`, "", 2))
    quiet <- vapply(r$t[-n] / 60, function(m) all(m < changes | m > changes + 5), logical(1))
    for (k in c("vrg", "mg", "fg")) {
      f <- c(vrg = body$f_brain, mg = body$f_muscle, fg = body$f_fat)[[k]]
      fromAmounts <- diff(amount(k)) / dt
      physiology <- r$amountScale * f * body$Q_cardiac * lb * (mid(r$p$lungs) - mid(r$p[[k]]))
      expect_lt(max(abs(fromAmounts - physiology)[quiet]), 0.01 * max(abs(physiology)))
    }
  }
})

# The blood, the cardiac output and the alveolar ventilation (Shafer,
# 2026-11-17, from GasMan's display, which shows them): mixed venous is the
# engine's own, and the arterial-to-venous gradient carries exactly what the
# tissues take up, Q lambda_b (P_arterial - P_venous), arterial blood being at
# the end-tidal partial pressure. Checked at normal cardiac output and with the
# Physiology slider at half, where the brain and heart are a sixth state.
test_that("the blood: the mixed venous gradient carries the uptake, at the cardiac output the engine ran on", {
  props <- getGasProperties()
  lb <- props$lambda_blood[props$gas == "sevoflurane"]
  for (cardiac in c(1, 0.5)) {
    body <- gasBodyPhysiology(getGasBody(70), cardiac)
    E <- gasPlot(WASHIN, 60, resolution = 4801, body = body)
    r <- viewerGasRun(E$sevoflurane, 0, 60)
    expect_equal(r$cardiacOutput, body$Q_cardiac)
    expect_equal(r$cardiacOutput, getGasBody(70)$Q_cardiac * cardiac, tolerance = 1e-12)
    expect_length(r$venous, length(r$t))
    # Venous below arterial while the tissues fill, and never above it here.
    expect_true(all(r$venous <= r$p$lungs + 1e-12))
    expect_lt(r$venous[r$t == 600], r$p$lungs[r$t == 600])
    expect_gt(r$venous[r$t == 600], 0)
    # What the tissues take, from their amounts, against the blood's gradient.
    amount <- function(k) r$amountScale * r$capacity[[k]] * r$p[[k]]
    n <- length(r$t)
    dt <- diff(r$t) / 60
    mid <- function(v) (v[-1] + v[-n]) / 2
    taken <- diff(amount("vrg") + amount("mg") + amount("fg")) / dt
    gradient <- r$amountScale * r$cardiacOutput * lb * (mid(r$p$lungs) - mid(r$venous))
    quiet <- vapply(r$t[-n] / 60, function(m) all(m < c(0, 15) | m > c(0, 15) + 5), logical(1))
    expect_lt(max(abs(taken - gradient)[quiet]), 0.01 * max(abs(gradient)))
  }
  # At normal cardiac output, the tissues weighted by their shares of it.
  body <- getGasBody(70)
  E <- gasPlot(WASHIN, 60)
  r <- viewerGasRun(E$sevoflurane, 0, 60)
  expect_equal(r$venous, body$f_brain * r$p$vrg + body$f_muscle * r$p$mg + body$f_fat * r$p$fg,
               tolerance = 1e-9)
  # The ventilation row is minute ventilation; 30% of it is dead space.
  expect_equal(unique(r$ventilation), 6)
  expect_equal(unique(r$alveolarVentilation), 6 * (1 - GAS_DEAD_SPACE_FRACTION))
  # And the agent's greenhouse effect travels with it.
  expect_equal(r$greenhouse$gwp100, 130)
  expect_equal(r$greenhouse$kgPerLitre, gasMolecularWeight("sevoflurane") / 1000 / GAS_VAPOUR_MOLAR_VOLUME)
})

test_that("GasMan's own dead space of 0 makes the alveolar ventilation the row's", {
  E <- gasPlot(WASHIN, 60, deadSpace = 0)
  r <- viewerGasRun(E$sevoflurane, 0, 60)
  expect_equal(unique(r$alveolarVentilation), 6)
})

test_that("a gas run from Min time counts the agent delivered from time 0", {
  E <- gasPlot(WASHIN, 60)
  r <- viewerGasRun(E$sevoflurane, 10, 60)
  expect_equal(r$t[1], 600)
  # (6 L/min at the flowmeters and the 2% the vaporizer adds to it)
  expect_equal(r$delivered[1], 10 * gasWithVapour(6, 2) * 2 * 10, tolerance = 1e-9)
})

test_that("GasMan's semi-closed circuit holds agent, and is counted", {
  E <- gasPlot(WASHIN, 60, circuit = "semi-closed")
  r <- viewerGasRun(E$sevoflurane, 0, 60)
  expect_equal(r$capacity$circuit, getGasBody(70)$V_circuit)
  held <- Reduce(`+`, lapply(names(r$capacity), function(k) r$amountScale * r$capacity[[k]] * r$p[[k]]))
  expect_gte(min(diff(r$delivered - held)), 0)
})

# Devin's round-3 audit, D-10, and ChatGPT's, G-02; Steven L. Shafer,
# 2026-12-01: "Yes, show liters at the machine, as at sea level."
test_that("the agent delivered is the vaporizer's flow times the setting at any altitude", {
  run <- function(agent, altitude) {
    d <- data.frame(Drug = c(agent, "oxygen", "ventilation"), Time = 0, Dose = c(6, 2, 6),
                    Units = c("%", "L/min", "L/min"))
    sim <- simulateGases(d, weight = 70, height = 170, age = 40, sex = "male", maximum = 10,
                         altitude = altitude)
    viewerGasRun(gasDrugEntries(sim, d, getDrugDefaultsGlobal(), maximum = 10, age = 40)[[agent]], 0, 10)
  }
  for (agent in c("desflurane", "sevoflurane")) {
    sea <- run(agent, 0)
    high <- run(agent, 3000)
    # 2 L/min at the flowmeters and 6% for 10 minutes: the vaporizer adds its
    # vapour, so 6% of 2/0.94 L/min, 1,277 mL (1,200 until 2026-12-02;
    # desflurane had read 848 at 3,000 m before the litres at the machine).
    # Desflurane's vaporizer keeps volume per cent, so the same at altitude;
    # a variable-bypass vaporizer keeps the partial pressure, which is a
    # larger share of thinner gas, so it adds more vapour there (8.5% of the
    # gas at 3,000 m, 1,311 mL)
    ratio <- barometricPressure(3000) / barometricPressure(0)
    share <- if (agent == "desflurane") 6 else 6 / ratio
    expect_equal(utils::tail(sea$delivered, 1), 10 * gasWithVapour(2, 6) * 6 * 10, tolerance = 1e-9)
    expect_equal(utils::tail(high$delivered, 1), 10 * gasWithVapour(2, share) * 6 * 10,
                 tolerance = 1e-9)
    # the agent still adds up: nothing vented that was not delivered
    held <- function(r) r$amountScale * Reduce(`+`, lapply(names(r$capacity), function(k)
      r$capacity[[k]] * r$p[[k]]))
    expect_gte(min(high$delivered - held(high)), -1e-6)
  }
  # the same molecules at altitude weigh less: the greenhouse effect of the
  # desflurane delivered is the pressure ratio's share of sea level's
  sea <- run("desflurane", 0); high <- run("desflurane", 3000)
  expect_equal(high$machineScale, barometricPressure(0) / barometricPressure(3000))
  expect_equal(high$greenhouse$kgPerLitre, sea$greenhouse$kgPerLitre / high$machineScale)
  expect_equal(run("sevoflurane", 3000)$machineScale, 1)
})

# Devin's review of PR 1154: a step in altitude after the run's end is in
# force for none of it
test_that("a descent after the end of the run leaves the litres at the machine", {
  d <- data.frame(Drug = c("desflurane", "oxygen", "ventilation"), Time = 0, Dose = c(6, 2, 6),
                  Units = c("%", "L/min", "L/min"))
  events <- function(time) {
    high <- checkPhysiologyEvent(c(altitude = 3000))
    ev <- data.frame(Time = c(0, time))
    for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- c(high[[f]], physiologyEventNormal()[[f]])
    ev
  }
  run <- function(time) {
    sim <- simulateGases(d, weight = 70, height = 170, age = 40, sex = "male", maximum = 10,
                         physiologyEvents = events(time))
    viewerGasRun(gasDrugEntries(sim, d, getDrugDefaultsGlobal(), maximum = 10, age = 40)$desflurane, 0, 10)
  }
  later <- run(30)
  expect_equal(later$machineScale, barometricPressure(0) / barometricPressure(3000))
  expect_equal(utils::tail(later$delivered, 1), 10 * gasWithVapour(2, 6) * 6 * 10, tolerance = 1e-9)
  # a descent within the run keeps the sea-level equivalent, one scale
  # serving the whole run
  inside <- run(5)
  expect_equal(inside$machineScale, 1)
  # the labels' setting is the dial throughout, whatever the amounts' scale
  expect_equal(range(inside$setting), c(6, 6))
  expect_equal(range(later$setting), c(6, 6))
})

# Antigravity's round-6 audit, V-05: from a Min time inside an endobronchial
# tube's interval the lung that left the ventilated gas before the window was
# not counted, and Vented read 19 mL too high at the end (delivered running
# from time 0, the agent held from the window's start)
test_that("a window that starts inside a tube's interval vents what a window from 0 does", {
  ev <- function(times, settings)
    data.frame(Time = times, do.call(rbind, lapply(settings, physiologyEventDecode)))
  dt <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = 0, Dose = c(6, 2, 6))
  sim <- simulateGases(dt, age = 40, maximum = 60,
                       physiologyEvents = ev(c(20, 30), c("endobronchial=1", "endobronchial=0")))
  entry <- gasDrugEntries(sim, dt, maximum = 60, age = 40)$sevoflurane
  # The viewer's own reckoning (gasSetup(), tools/viewer/src/gas.js)
  vented <- function(r) {
    n <- length(r$t); v <- numeric(n)
    joined <- if (is.null(r$lungsJoined)) 0 else r$lungsJoined
    for (i in seq_len(n)) {
      held <- sum(vapply(c("circuit", "lungs", "vrg", "mg", "fg"), function(k)
        (if (k == "lungs" && !is.null(r$lungsCapacity)) r$lungsCapacity[i] else r$capacity[[k]]) * r$p[[k]][i], 0))
      if (!is.null(r$reservoirHeld)) held <- held + r$reservoirHeld[i]
      if (i > 1 && !is.null(r$lungsCapacity))
        joined <- joined + (r$lungsCapacity[i] - r$lungsCapacity[i - 1]) * r$p$lungs[i]
      v[i] <- max(if (i > 1) v[i - 1] else 0, r$delivered[i] - r$amountScale * (held - joined))
      if (i == n) attr(v, "held") <- r$amountScale * (held - joined)
    }
    v
  }
  whole <- viewerGasRun(entry, 0, 60)
  expect_null(whole$lungsJoined)
  for (m in c(25, 35)) {
    r <- viewerGasRun(entry, m, 60)
    expect_false(is.null(r$lungsJoined))
    v <- vented(r)
    # held + vented = delivered at the last sample, and the same as from 0
    expect_equal(utils::tail(v, 1) + attr(v, "held"), utils::tail(r$delivered, 1), tolerance = 1e-9)
    expect_equal(utils::tail(v, 1), utils::tail(vented(whole), 1), tolerance = 1e-9)
  }
})

# Antigravity's round-6 audit, V-07 (B): with the sliders off normal and no
# physiology events, a drug the sliders do not change (the app's "Not changed")
# was drawn under the sliders' settings in amber
test_that("the physiology line is sent only for a drug the sliders change", {
  off <- c(liver = 0.1, renal = 1, cardiac = 1, gi = 1, temperature = 28)
  run <- function(drug, units = "mg") {
    doses <- data.frame(Drug = drug, Time = 0, Dose = 100, Units = units, stringsAsFactors = FALSE)
    viewerRun(viewerEntry(doses, 60), 0, 60, physiology = off)
  }
  expect_false("lidocaine" %in% physiologyDrugs())
  # drawn at normal physiology, and its line says so, as for a drug the
  # physiology events do not change (viewerFollowsPhysiologyEvents())
  normal <- run("lidocaine")$physiology
  expect_equal(normal$liver, 1)
  expect_equal(normal$temperature, 37)
  expect_true("propofol" %in% physiologyDrugs())
  shown <- run("propofol")$physiology
  expect_equal(shown$liver, 0.1)
  expect_equal(shown$temperature, 28)
  # a model chosen for this patient that the sliders cannot scale
  expect_false(viewerChangedByPhysiology(list(drug = "propofol", slidersSkipped = TRUE)))
})

test_that("a gas run with the vessel-rich group split sends the brain's own series (Devin's review of PR 1217)", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "air", "sevoflurane"), Time = 0,
                   Dose = c(5.2, 1, 1, 2), Units = c("L/min (FGC)", "L/min", "L/min", "%"))
  ev <- physiologyEventsFrom(eventTableRows(10, "Physiology", physiologyEventEncode(c(cardiac = 0.5))))
  sim <- simulateGases(DT, weight = 70, age = 40, maximum = 30, physiologyEvents = ev)
  E <- gasDrugEntries(sim, DT, maximum = 30, age = 40)
  r <- viewerGasRun(E$sevoflurane, 0, 30)
  expect_true(isTRUE(r$vrgSplit))
  expect_length(r$brain, length(r$t))
  # the brain's own state, not the group's volume-weighted mean
  brain <- sim$results[sim$results$Drug == "sevoflurane" & sim$results$Site == "Brain", ]
  at <- stats::approx(brain$Time, brain$Y, 20 , ties = "ordered")$y
  expect_equal(r$brain[which.min(abs(r$t / 60 - 20))], at, tolerance = 1e-3)
  # without a split, none
  plain <- gasDrugEntries(simulateGases(DT, weight = 70, age = 40, maximum = 30), DT, maximum = 30, age = 40)
  expect_null(viewerGasRun(plain$sevoflurane, 0, 30)$brain)
})
