# Caffeine in adults, oral (R/drugs_caffeine.R): Csajka 2005's one-compartment
# model with first-order absorption, apparent oral parameters, dosed as
# caffeine (base).  Drafted by Claude Code, 2026-12-06.  Expectations from the
# source's Table 3 and Results (PMID_15752380.pdf), not from the drug file.

events <- data.frame(Time = double(), Event = character())

test_that("the published values: CL/F 0.083 L/min, V/F 38.6 L, ka 0.064 /min", {
  # switch off: the published values for everyone
  for (p in list(c(70, 170, 35), c(50, 160, 60), c(110, 185, 25))) {
    for (s in c("male", "female")) {
      set <- caffeine(p[1], p[2], p[3], s, adjustToFFM = FALSE)$PK$default
      expect_equal(c(set$cl1, set$v1, set$ka_PO), c(0.083, 38.6, 0.064))
      expect_equal(c(set$bioavailability_PO, set$tlag_PO), c(1, 0))
      expect_equal(c(set$v2, set$v3, set$cl2, set$cl3), c(1, 1, 0, 0))
    }
  }
  # the half-life the Results (5.3 h) and the Discussion (5.4 h) print
  set <- caffeine(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(round(log(2) * set$v1 / set$cl1 / 60, 1), 5.4)
  # and the oral contraceptives' recorded factor gives the printed 0.038 L/min
  # and 11.7 h (the Discussion; 11.8 h in the Results)
  oc <- 0.083 * (1 - CAFFEINE_OC_DECREASE)
  expect_equal(round(oc, 3), 0.038)
  expect_equal(round(log(2) * 38.6 / oc / 60, 1), 11.7)
})

test_that("the switch on scales by fat-free mass about the 70 kg reference man", {
  ref <- caffeine(70, 170, 35, "male")$PK$default
  expect_equal(c(ref$cl1, ref$v1), c(0.083, 38.6))
  for (p in list(c(60, 165, 30, "female"), c(100, 180, 45, "male"))) {
    f <- pkSizeFactors(as.numeric(p[1]), as.numeric(p[2]), as.numeric(p[3]), p[4], TRUE)
    set <- caffeine(as.numeric(p[1]), as.numeric(p[2]), as.numeric(p[3]), p[4])$PK$default
    expect_equal(set$v1, 38.6 * f$volume)
    expect_equal(set$cl1, 0.083 * f$clearance)
    expect_equal(set$ka_PO, 0.064)
  }
  # a 60 kg, 165 cm, 30-year-old woman, pinned
  w <- caffeine(60, 165, 30, "female")$PK$default
  expect_equal_rounded(28.35859, w$v1, tolerance = 1e-5)
  expect_equal_rounded(0.06586445, w$cl1, tolerance = 1e-5)
})

test_that("the engine draws the one-compartment oral solution exactly", {
  set <- getDrugPK("caffeine", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  ka <- 0.064; k <- 0.083 / 38.6
  bateman <- function(t, dose) dose * ka / (38.6 * (ka - k)) * (exp(-k * t) - exp(-ka * t))
  dt <- data.frame(Drug = "caffeine", Time = 0, Dose = 200, Units = "mg PO")
  w <- simulateDrugsWithCovariates(dt, events, 70, 170, 35, "male", 24 * 60, FALSE,
                                   adjustToFFM = FALSE)$caffeine$wide
  t <- w$Time[w$Time > 0]
  ref <- bateman(t, 200)
  expect_lt(max(abs(w$Plasma[w$Time > 0] - ref)) / max(ref), 1e-6)
  # 200 mg: a peak of 4.6 mg/L at 55 min
  tPeak <- log(ka / k) / (ka - k)
  expect_equal(round(tPeak), 55)
  expect_equal(round(bateman(tPeak, 200), 1), 4.6)
  # mg/kg PO is mg PO times the weight
  wk <- simulateDrugsWithCovariates(
    data.frame(Drug = "caffeine", Time = 0, Dose = 2, Units = "mg/kg PO"),
    events, 70, 170, 35, "male", 24 * 60, FALSE, adjustToFFM = FALSE)$caffeine$wide
  expect_equal(max(wk$Plasma), 140 / 200 * max(w$Plasma), tolerance = 1e-6)
})

test_that("200 mg every 6 hours (qid) accumulates as the half-life predicts", {
  k <- 0.083 / 38.6; tau <- 6 * 60
  dt <- data.frame(Drug = "caffeine", Time = 0, Dose = 200, Units = "mg PO qid")
  w <- simulateDrugsWithCovariates(dt, events, 70, 170, 35, "male", 5 * 1440, FALSE,
                                   adjustToFFM = FALSE)$caffeine$wide
  # the average at steady state is the dose rate over the clearance: 200 mg per
  # 6 h over 4.98 L/h is 6.7 mg/L
  last <- w$Time >= 4 * 1440 & w$Time <= 4 * 1440 + tau
  avg <- sum(diff(w$Time[last]) * (head(w$Plasma[last], -1) + tail(w$Plasma[last], -1)) / 2) / tau
  expect_equal(avg, 200 / tau / 0.083, tolerance = 0.01)
})

test_that("caffeine is offered by mouth only, in mg of caffeine, with no band", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "caffeine", ]
  expect_equal(row$Category, "Stimulants")
  u <- unlist(row$Units)
  expect_true(all(grepl(" PO", u)))
  expect_true(all(doseRoute(u) == ROUTE_PO))
  expect_false(any(grepl("citrate", u)))
  expect_equal(c(row$Lower, row$Upper, row$Typical, row$MEAC), c(0, 0, 0, 0))
  pk <- caffeine(70, 170, 35, "male")
  expect_equal(c(pk$tPeak, pk$MEAC, pk$typical), c(0, 0, 0))
})
