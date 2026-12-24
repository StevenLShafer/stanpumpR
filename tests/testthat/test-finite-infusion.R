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
