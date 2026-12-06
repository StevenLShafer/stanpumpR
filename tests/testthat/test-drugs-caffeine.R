# Caffeine in adults (R/drugs_caffeine.R): by mouth, Csajka 2005's
# one-compartment model with first-order absorption and apparent oral
# parameters; by vein, Lammers 2017's one compartment, run as a parallel
# system that takes only intravenous doses.  Dosed as caffeine (base), or by
# vein as caffeine citrate or caffeine and sodium benzoate.  Drafted by Claude
# Code, 2026-12-06.  Expectations from the sources' tables (Csajka Table 3,
# PMID_15752380.pdf; Lammers Tables 1 and 3, PMID_28229374.pdf) and the
# labels, not from the drug file.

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

test_that("the intravenous fit: CL 6.67 L/h and V 50.5 L at Lammers' cohort man", {
  iv <- function(...) getDrugPK("caffeine", ...)$parallelSystems[[1]]
  sys <- iv(70, 170, 35, "male", adjustToFFM = FALSE)
  expect_equal(sys$routes, ROUTE_IV)
  # switch off: the published values for everyone
  for (p in list(c(70, 170, 35), c(50, 160, 60), c(110, 185, 25))) {
    for (s in c("male", "female")) {
      set <- iv(p[1], p[2], p[3], s, adjustToFFM = FALSE)$PK$default
      expect_equal(c(set$cl1 * 60, set$v1), c(6.67, 50.5))
    }
  }
  # switch on: the cohort's median man (80 kg, 186 cm, 23 years) gets them,
  # anyone else the fat-free-mass ratio to him
  cohort <- iv(80, 186, 23, "male")$PK$default
  expect_equal(c(cohort$cl1 * 60, cohort$v1), c(6.67, 50.5))
  f  <- pkSizeFactors(60, 165, 30, "female", TRUE)
  f0 <- pkSizeFactors(80, 186, 23, "male", TRUE)
  set <- iv(60, 165, 30, "female")$PK$default
  expect_equal(set$v1, 50.5 * f$volume / f0$volume)
  expect_equal(set$cl1, 6.67 / 60 * f$clearance / f0$clearance)
  # the reference man, pinned: 43.3 L and 5.94 L/h
  ref <- iv(70, 170, 35, "male")$PK$default
  expect_equal_rounded(43.31362, ref$v1, tolerance = 1e-5)
  expect_equal_rounded(5.944641, ref$cl1 * 60, tolerance = 1e-5)
  # the oral system is untouched by the intravenous one
  expect_equal(getDrugPK("caffeine", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default$cl1,
               0.083)
})

test_that("an intravenous dose follows the one-compartment solution, an oral dose the oral fit", {
  run <- function(dt) simulateDrugsWithCovariates(dt, events, 80, 186, 23, "male", 600, FALSE,
                                                  adjustToFFM = FALSE)$caffeine$wide
  k <- 6.67 / 50.5 / 60
  w <- run(data.frame(Drug = "caffeine", Time = 0, Dose = 50, Units = "mg"))
  t <- w$Time[w$Time > 0]
  ref <- 50 / 50.5 * exp(-k * t)
  expect_lt(max(abs(w$Plasma[w$Time > 0] - ref)) / max(ref), 1e-6)
  # an infusion: 250 mg over an hour, the exact constant-rate solution
  wi <- run(data.frame(Drug = "caffeine", Time = c(0, 60), Dose = c(250, 0),
                       Units = "mg/hr"))
  r <- 250 / 60
  inf <- ifelse(wi$Time <= 60, r / (k * 50.5) * (1 - exp(-k * wi$Time)),
                r / (k * 50.5) * (1 - exp(-k * 60)) * exp(-k * (wi$Time - 60)))
  expect_lt(max(abs(wi$Plasma - inf)) / max(inf), 1e-6)
  # oral and intravenous together: the sum of the two runs
  po <- data.frame(Drug = "caffeine", Time = 30, Dose = 200, Units = "mg PO")
  both <- run(rbind(data.frame(Drug = "caffeine", Time = 0, Dose = 50, Units = "mg"), po))
  alone <- run(po)
  common <- intersect(both$Time, intersect(alone$Time, w$Time))
  expect_equal(both$Plasma[match(common, both$Time)],
               alone$Plasma[match(common, alone$Time)] + w$Plasma[match(common, w$Time)],
               tolerance = 1e-8)
})

test_that("both routes agree with Blanchard and Sawers 1983, which neither fit saw", {
  # Blanchard J, Sawers SJA, Eur J Clin Pharmacol 1983;24:93-98, Table 1: ten
  # men of 79.5 kg given 5 mg/kg by vein (infused over 30 min) and by mouth;
  # areas normalized to exactly 5 mg/kg.  No height printed, so the published
  # values (switch off).
  w <- 79.5
  auc <- function(dt, k) {
    r <- simulateDrugsWithCovariates(dt, events, w, 180, 21.8, "male", 6000, FALSE,
                                     adjustToFFM = FALSE)$caffeine$wide
    sum(diff(r$Time) * (head(r$Plasma, -1) + tail(r$Plasma, -1)) / 2) +
      r$Plasma[nrow(r)] / k
  }
  iv <- auc(data.frame(Drug = "caffeine", Time = c(0, 30), Dose = c(5 * w * 2, 0),
                       Units = "mg/hr"), 6.67 / 50.5 / 60)
  po <- auc(data.frame(Drug = "caffeine", Time = 0, Dose = 5 * w, Units = "mg PO"),
            0.083 / 38.6)
  # the exact areas, dose over clearance
  expect_equal(iv, 5 * w / (6.67 / 60), tolerance = 1e-3)   # trapezoids
  expect_equal(po, 5 * w / 0.083, tolerance = 1e-3)
  # within 15% of the measured 4213.8 and 4188.2 mcg.min/mL, one each side
  expect_equal(round(iv / 4213.8, 2), 0.85)
  expect_equal(round(po / 4188.2, 2), 1.14)
  # and the dose basis: read as caffeine citrate, Csajka's CL/F would halve
  # and the oral area would be 2.3 times the measured one
  expect_gt(2 * po / 4188.2, 2.2)
})

test_that("caffeine citrate and caffeine and sodium benzoate are half caffeine", {
  run <- function(dose, units) max(simulateDrugsWithCovariates(
    data.frame(Drug = "caffeine", Time = 0, Dose = dose, Units = units),
    events, 70, 170, 35, "male", 600, FALSE)$caffeine$wide$Plasma)
  base <- run(250, "mg")
  # the Cafcit label: 20 mg of caffeine citrate is 10 mg of caffeine base
  expect_equal(run(500, "mg citrate"), base, tolerance = 1e-10)
  # American Regent's label: 250 mg/mL, 125 mg/mL caffeine
  expect_equal(run(500, "mg caffeine and sodium benzoate"), base, tolerance = 1e-10)
  expect_equal(run(500 / 70, "mg/kg citrate"), base, tolerance = 1e-10)
  expect_true(caffeineSodiumBenzoateUnits %in% allUnits)
  expect_equal(doseRoute(caffeineSodiumBenzoateUnits), ROUTE_IV)
  expect_false(isRateUnit(caffeineSodiumBenzoateUnits))
})

test_that("caffeine is offered by mouth and by vein, in mg of caffeine or a named salt, with no band", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "caffeine", ]
  expect_equal(row$Category, "Stimulants")
  u <- unlist(row$Units)
  expect_setequal(unique(doseRoute(u)), c(ROUTE_IV, ROUTE_PO))
  iv <- u[doseRoute(u) == ROUTE_IV]
  expect_setequal(iv, c("mg", "mg/kg", "mg/hr", "mg/kg/hr", caffeineCitrateUnits,
                        caffeineSodiumBenzoateUnits))
  # an oral salt is not offered: oral caffeine is labelled as caffeine
  expect_false(any(grepl("citrate|benzoate", u[doseRoute(u) == ROUTE_PO])))
  expect_equal(c(row$Lower, row$Upper, row$Typical, row$MEAC), c(0, 0, 0, 0))
  pk <- caffeine(70, 170, 35, "male")
  expect_equal(c(pk$tPeak, pk$MEAC, pk$typical), c(0, 0, 0))
})
