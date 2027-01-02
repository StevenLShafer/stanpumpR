# Finite intravenous infusions ("mg over 30 min"): the aminoglycoside peak
# needs the real infusion, not a bolus (R/finite-infusion.R, [decision 9]).

local_mocked_bindings(outputComments = function(...) {})

hour <- MINS_PER_HOUR
noEvents <- data.frame(Time = numeric(0), Event = character(0))
rows <- function(...) do.call(rbind, lapply(list(...), function(x)
  data.frame(Drug = x[[1]], Time = as.numeric(x[[2]]), Dose = as.numeric(x[[3]]),
             Units = x[[4]], stringsAsFactors = FALSE)))
mk <- function(DT) recalculatePK(NULL, getDrugDefaultsGlobal(), DT,
                                 age = 60, weight = 70, height = 170, sex = "male")

test_that("a finite-infusion unit is recognised and its minutes read", {
  expect_true(all(isFiniteInfusionUnit(c("mg over 30 min", "mg/kg over 30 min"))))
  # The scheduled form ends in its frequency, so the base test does not match
  # it (expandScheduledDoses strips the frequency before this runs)
  expect_false(isFiniteInfusionUnit("mg over 30 min qd"))
  expect_false(isFiniteInfusionUnit("mg"))
  expect_false(isFiniteInfusionUnit("mg/hr"))
  expect_equal(finiteInfusionMinutes(c("mg over 30 min", "mg/kg over 30 min", "mg")),
               c(30, 30, NA_real_))
  # Not a rate unit, and intravenous by route
  expect_false(isRateUnit("mg over 30 min"))
  expect_equal(unname(doseRoute("mg over 30 min")), "IV")
})

test_that("expandFiniteInfusions rewrites a dose into a rate on/off pair", {
  d <- rows(c("gentamicin", 0, 120, "mg over 30 min"))
  out <- expandFiniteInfusions(d)
  expect_equal(out$Units, c("mg/hr", "mg/hr"))
  expect_equal(out$Time, c(0, 30))
  expect_equal(out$Dose, c(240, 0))                 # 120 mg over 0.5 h = 240 mg/hr
  # Per kilogram keeps the /kg rate for the engine to scale by weight
  dk <- rows(c("tobramycin", 0, 2, "mg/kg over 30 min"))
  expect_equal(expandFiniteInfusions(dk)$Units, c("mg/kg/hr", "mg/kg/hr"))
  expect_equal(expandFiniteInfusions(dk)$Dose, c(4, 0))
  # A table with no finite infusion is unchanged
  plain <- rows(c("gentamicin", 0, 120, "mg"))
  expect_identical(expandFiniteInfusions(plain), plain)
})

test_that("the scheduled form expands to its repeats and then to rate pairs", {
  sch <- rows(c("gentamicin", 0, 120, "mg over 30 min bid"))   # bid = every 12 h
  base <- expandScheduledDoses(sch, 48 * hour)$dose
  expect_true(all(base$Units == "mg over 30 min"))
  expect_equal(base$Time, seq(0, 48 * hour, by = 12 * hour))   # 0, 12, 24, 36, 48 h
  pairs <- expandFiniteInfusions(base)
  expect_true(all(pairs$Units == "mg/hr"))
  expect_equal(nrow(pairs), 2 * nrow(base))                    # an on and an off each
  expect_true(all(c(0, 30, 12 * hour, 12 * hour + 30) %in% pairs$Time))
})

test_that("a finite infusion simulates as the explicit rate pair, not a bolus", {
  at <- c(5, 15, 30, 45, 60, 120)
  plasma <- function(DT) {
    w <- processdoseTable(DT, noEvents, mk(DT), 240, FALSE)$gentamicin$wide
    stats::approx(w$Time, w$Plasma, at)$y
  }
  finite <- plasma(rows(c("gentamicin", 0, 120, "mg over 30 min")))
  pair   <- plasma(rows(c("gentamicin", 0, 240, "mg/hr"), c("gentamicin", 30, 0, "mg/hr")))
  bolus  <- plasma(rows(c("gentamicin", 0, 120, "mg")))
  expect_equal(finite, pair, tolerance = 1e-9)
  # The infusion rises to its peak at the end of the infusion; the bolus is
  # highest at once and already falling
  expect_lt(finite[1], finite[3])                   # 5 min below the 30-min peak
  expect_gt(bolus[1], bolus[3])                     # bolus falling from the start
  expect_gt(bolus[1], 2 * finite[1])                # and far higher early
})

test_that("Suggest a schedule can target an aminoglycoside peak after the infusion", {
  given <- rows(c("gentamicin", 0, 350, "mg over 30 min qd"))
  s <- tdmSchedule("gentamicin", mk(given), given, noEvents, start = 24 * hour,
                   units = "mg over 30 min qd", change = "day", maintenance = 24 * hour,
                   target = list(metric = "after", value = 20, lower = 15, upper = 40,
                                 after = 60),
                   reachBy = 24 * hour, holdTo = 72 * hour)
  expect_true(all(s$rows$Units == "mg over 30 min qd"))
  expect_equal(nrow(s$rows), 1)                     # one maintenance dose
  expect_gt(s$inBand, 0.99)
  # The peak (read 60 min after the dose, 30 min after the 30-min infusion) is
  # in the 15-40 band
  expect_true(all(s$metric$Value >= 15 - 1e-6 & s$metric$Value <= 40 + 1e-6))
})

# Mannitol's finite infusions, in grams (Steven L. Shafer, 2026-12-26: "Build
# both"): "g over 30 min" and "g/kg over 30 min", alone or every 8, 6 or 4
# hours.  The label gives 0.25 g/kg "as an intravenous infusion over 30
# minutes which may be repeated every six to eight hours".  Since 2026-12-30
# also over 15 minutes (the infusion of Kaneda 2010, repeated the same ways)
# and over 5 minutes (a bolus, one dose), which Michael M. Todd asked for when
# he reviewed the mannitol teaching scenarios.

mannitolAt <- function(DT, at, weight = 80, maximum = 1440) {
  w <- suppressMessages(withOutputTimes(at, simulateDrugsWithCovariates(
    DT, noEvents, weight, 178, 45, "male", maximum, FALSE)))$mannitol$wide
  w$Plasma[match(at, w$Time)]
}

test_that("the gram units are finite infusions, with their own repeats", {
  # three lengths since 2026-12-30: the label's 30 minutes first, then the 15
  # minutes of Kaneda 2010 and a 5-minute bolus (Michael M. Todd's review)
  expect_equal(finiteInfusionGramUnits,
               c("g over 30 min", "g/kg over 30 min", "g over 15 min", "g/kg over 15 min",
                 "g over 5 min", "g/kg over 5 min"))
  expect_true(all(isFiniteInfusionUnit(finiteInfusionGramUnits)))
  expect_equal(finiteInfusionMinutes(finiteInfusionGramUnits), c(30, 30, 15, 15, 5, 5))
  # the rate each is delivered at keeps its own amount: grams stay grams
  expect_equal(finiteInfusionRateUnit(c("g over 30 min", "g/kg over 30 min",
                                        "mg over 30 min", "mg/kg over 30 min")),
               c("g/hr", "g/kg/hr", "mg/hr", "mg/kg/hr"))
  expect_true(all(finiteInfusionRateUnit(finiteInfusionGramUnits) %in% infusionUnits))
  expect_true(all(finiteInfusionGramUnits %in% allUnits))
  expect_false(any(isRateUnit(finiteInfusionGramUnits)))
  expect_equal(unname(doseRoute(finiteInfusionGramUnits)), rep("IV", 6))
  # every 8, 6 or 4 hours, and nothing else; the 30- and 15-minute infusions
  # repeat and the 5-minute bolus is one dose
  expect_equal(finiteInfusionGramRepeatedUnits,
               c("g over 30 min", "g/kg over 30 min", "g over 15 min", "g/kg over 15 min"))
  repeated <- as.vector(t(outer(finiteInfusionGramRepeatedUnits, c("tid", "qid", "q4h"), paste)))
  expect_true(all(repeated %in% scheduledUnits))
  expect_false(any(grepl(" over 5 min ", scheduledUnits)))
  expect_equal(unname(scheduleInterval(paste("g/kg over 15 min", c("tid", "qid", "q4h")))),
               c(8, 6, 4) * hour)
  expect_equal(scheduleBaseUnit("g over 15 min q4h"), "g over 15 min")
  expect_equal(unname(scheduleInterval(paste("g/kg over 30 min", c("tid", "qid", "q4h")))),
               c(8, 6, 4) * hour)
  expect_equal(scheduleBaseUnit("g/kg over 30 min qid"), "g/kg over 30 min")
  expect_false(any(paste(finiteInfusionGramUnits, "qd") %in% scheduledUnits))
  expect_false(any(paste(finiteInfusionGramUnits, "bid") %in% scheduledUnits))
  # mannitol offers every one; Unasyn offers the 15-minute ones alone, that
  # being the infusion its own label and Reeder 2023 give it (2026-12-31).
  # No other drug offers any: a drug that needs a finite infusion in grams
  # joins this test with the units it offers and why.
  defaults <- getDrugDefaultsGlobal()
  offers <- vapply(defaults$Units, function(u) any(grepl("^g(/kg)? over ", u)), logical(1))
  expect_setequal(defaults$Drug[offers], c("mannitol", "Unasyn"))
  expect_true(all(c(finiteInfusionGramUnits, repeated) %in% getDrugDefaults("mannitol")$Units[[1]]))
  unasyn <- getDrugDefaults("Unasyn")$Units[[1]]
  unasyn <- unasyn[grepl("^g(/kg)? over ", unasyn)]
  expect_setequal(unasyn, c("g over 15 min", paste("g over 15 min", c("tid", "qid", "q4h"))))
})

test_that("a dose of mannitol over 30 minutes is the rate and its zero", {
  d <- rows(c("mannitol", 0, 1, "g/kg over 30 min"))
  out <- expandFiniteInfusions(d)
  expect_equal(out$Units, c("g/kg/hr", "g/kg/hr"))
  expect_equal(out$Time, c(0, 30))
  expect_equal(out$Dose, c(2, 0))                    # 1 g/kg over 0.5 h
  at <- c(10, 30, 60, 240, 480)
  finite <- mannitolAt(d, at)
  pair <- mannitolAt(rows(c("mannitol", 0, 2, "g/kg/hr"), c("mannitol", 30, 0, "g/kg/hr")), at)
  expect_equal(finite, pair, tolerance = 1e-12)
  # the osmolality peaks as the infusion ends and falls from there
  expect_gt(finite[2], finite[1])
  expect_gt(finite[2], finite[3])
  expect_gt(finite[2], OSMOLALITY_DEFAULT + 10)
  # grams and grams per kilogram agree at the patient's weight, and only there
  expect_equal(mannitolAt(rows(c("mannitol", 0, 80, "g over 30 min")), at), finite, tolerance = 1e-12)
  expect_false(isTRUE(all.equal(
    mannitolAt(rows(c("mannitol", 0, 80, "g over 30 min")), at, weight = 60),
    mannitolAt(d, at, weight = 60))))
})

test_that("a dose over 15 minutes and a 5-minute bolus are the same dose at their own rates", {
  # 1 g/kg is 4 g/kg/hr for 15 minutes and 12 g/kg/hr for 5
  for (m in c(15, 5)) {
    unit <- sprintf("g/kg over %d min", m)
    d <- rows(c("mannitol", 0, 1, unit))
    out <- expandFiniteInfusions(d)
    expect_equal(out$Units, c("g/kg/hr", "g/kg/hr"), info = unit)
    expect_equal(out$Time, c(0, m), info = unit)
    expect_equal(out$Dose, c(60 / m, 0), info = unit)
    at <- c(m, 30, 60, 240, 480)
    finite <- mannitolAt(d, at)
    pair <- mannitolAt(rows(c("mannitol", 0, 60 / m, "g/kg/hr"), c("mannitol", m, 0, "g/kg/hr")), at)
    expect_equal(finite, pair, tolerance = 1e-12, info = unit)
    # in grams at the patient's weight it is the same dose
    expect_equal(mannitolAt(rows(c("mannitol", 0, 80, sprintf("g over %d min", m))), at), finite,
                 tolerance = 1e-12, info = unit)
  }
  # the faster the same dose is given the higher its peak, and the peak is as
  # the infusion ends; four hours on the three are within 0.2 mOsm/kg
  peak <- vapply(c(30, 15, 5), function(m)
    mannitolAt(rows(c("mannitol", 0, 1, sprintf("g/kg over %d min", m))), m), numeric(1))
  expect_true(all(diff(peak) > 2))
  late <- vapply(c(30, 15, 5), function(m)
    mannitolAt(rows(c("mannitol", 0, 1, sprintf("g/kg over %d min", m))), 240), numeric(1))
  expect_lt(diff(range(late)), 0.2)
  # the 15-minute infusion repeats as the 30-minute one does
  at <- c(15, 355, 375, 715, 735)
  byHand <- do.call(rows, unlist(lapply(c(0, 6, 12, 18) * hour, function(s) list(
    c("mannitol", s, 4, "g/kg/hr"), c("mannitol", s + 15, 0, "g/kg/hr"))), recursive = FALSE))
  expect_equal(mannitolAt(rows(c("mannitol", 0, 1, "g/kg over 15 min qid")), at),
               mannitolAt(byHand, at), tolerance = 1e-12)
  # a bolus that repeats is not a unit: the dose table refuses it
  expect_false("g/kg over 5 min qid" %in% c(allUnits, scheduledUnits))
  expect_false("g/kg over 5 min qid" %in% getDrugDefaults("mannitol")$Units[[1]])
})

test_that("mannitol every 6 hours is one row, and a 0 in its unit stops it", {
  at <- c(30, 355, 390, 715, 750, 1075, 1110, 1435)
  everySix <- rows(c("mannitol", 0, 1, "g/kg over 30 min qid"))
  byHand <- do.call(rows, unlist(lapply(c(0, 6, 12, 18) * hour, function(s) list(
    c("mannitol", s, 2, "g/kg/hr"), c("mannitol", s + 30, 0, "g/kg/hr"))), recursive = FALSE))
  expect_equal(mannitolAt(everySix, at), mannitolAt(byHand, at), tolerance = 1e-12)
  # every 8 and every 4 hours are their own intervals
  for (f in list(c("tid", 8), c("q4h", 4))) {
    starts <- seq(0, 24 * hour - 1, by = as.numeric(f[2]) * hour)
    hand <- do.call(rows, unlist(lapply(starts, function(s) list(
      c("mannitol", s, 2, "g/kg/hr"), c("mannitol", s + 30, 0, "g/kg/hr"))), recursive = FALSE))
    expect_equal(mannitolAt(rows(c("mannitol", 0, 1, paste("g/kg over 30 min", f[1]))), at),
                 mannitolAt(hand, at), tolerance = 1e-12, info = f[1])
  }
  # a scheduled 0 in the schedule's own unit stops it: one dose and no more
  stopped <- rows(c("mannitol", 0, 1, "g/kg over 30 min qid"),
                  c("mannitol", 6 * hour, 0, "g/kg over 30 min qid"))
  expect_equal(mannitolAt(stopped, at),
               mannitolAt(rows(c("mannitol", 0, 1, "g/kg over 30 min")), at), tolerance = 1e-12)
  # and the repeats kept for export stay in the unit the dose was entered in
  kept <- simulateDrugsWithCovariates(everySix, noEvents, 80, 178, 45, "male", 1440, FALSE)$mannitol$scheduled
  # (the one at the end of the plot included, as every schedule's is)
  expect_true(all(kept$Units == "g/kg over 30 min"))
  expect_equal(kept$Time, c(6, 12, 18, 24) * hour)
})

test_that("a 0 while a dose is being given ends the dose there, and one after it does not", {
  # A dose of 0 in a finite-infusion unit is a rate of 0 from its own time, so
  # placed at 15 minutes it stops the dose half given and cancels the repeats.
  # The help said the opposite until Devin's review of PR 1448.
  at <- c(15, 30, 45, 120, 360, 390, 420)
  midDose <- rows(c("mannitol", 0, 1, "g/kg over 30 min qid"),
                  c("mannitol", 15, 0, "g/kg over 30 min qid"))
  halfByHand <- rows(c("mannitol", 0, 2, "g/kg/hr"), c("mannitol", 15, 0, "g/kg/hr"))
  whole <- rows(c("mannitol", 0, 1, "g/kg over 30 min"))
  expect_equal(mannitolAt(midDose, at), mannitolAt(halfByHand, at), tolerance = 1e-12)
  # which is half the mannitol of a whole dose: less at every time after it
  expect_true(all(mannitolAt(midDose, at[-1]) < mannitolAt(whole, at[-1])))
  # and the same of one dose that is not repeated, with a 0 typed in its unit
  expect_equal(mannitolAt(rows(c("mannitol", 0, 1, "g/kg over 30 min"),
                               c("mannitol", 15, 0, "g/kg over 30 min")), at),
               mannitolAt(halfByHand, at), tolerance = 1e-12)
  # a 0 after the dose has ended leaves it whole and cancels only the repeats
  for (when in c(30, 45, 200)) {
    after <- rows(c("mannitol", 0, 1, "g/kg over 30 min qid"),
                  c("mannitol", when, 0, "g/kg over 30 min qid"))
    expect_equal(mannitolAt(after, at), mannitolAt(whole, at), tolerance = 1e-12, info = when)
  }
  # the aminoglycosides' unit is the same mechanism
  gentamicinAt <- function(DT) {
    w <- suppressMessages(withOutputTimes(at, simulateDrugsWithCovariates(
      DT, noEvents, 80, 178, 45, "male", 1440, FALSE)))$gentamicin$wide
    w$Plasma[match(at, w$Time)]
  }
  expect_equal(
    gentamicinAt(rows(c("gentamicin", 0, 400, "mg over 30 min tid"),
                      c("gentamicin", 15, 0, "mg over 30 min tid"))),
    gentamicinAt(rows(c("gentamicin", 0, 800, "mg/hr"), c("gentamicin", 15, 0, "mg/hr"))),
    tolerance = 1e-12)
})

test_that("a measured gap is fitted on mannitol entered in the new unit", {
  # the Bayesian update reads the doses through the same expansion: the
  # schedule and the sixteen rows it stands for give one estimate
  everySix <- rows(c("mannitol", 0, 1, "g/kg over 30 min qid"),
                   c("mannitol", 48 * hour, 0, "g/kg over 30 min qid"))
  byHand <- do.call(rows, unlist(lapply(seq(0, 42, by = 6) * hour, function(s) list(
    c("mannitol", s, 2, "g/kg/hr"), c("mannitol", s + 30, 0, "g/kg/hr"))), recursive = FALSE))
  obs <- data.frame(Drug = "mannitol", Time = c(0, 355, 715, 1075, 1435),
                    Concentration = c(17, 20, 30, 35, 38))
  fit <- function(DT) {
    build <- function(individual = NULL)
      recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = 45, weight = 80, height = 178,
                    sex = "male", individual = individual)
    suppressMessages(bayesianUpdateDrugs(build(), DT, noEvents, obs,
      rebuild = function(drug, individual) build(individual)[[drug]]))$fits$mannitol
  }
  a <- fit(everySix); b <- fit(byHand)
  expect_true(a$converged)
  expect_lt(a$clearance, 0.8)
  expect_equal(c(a$clearance, a$volume, a$gapBaseline), c(b$clearance, b$volume, b$gapBaseline),
               tolerance = 1e-6)
})
