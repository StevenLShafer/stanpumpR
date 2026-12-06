# Caffeine in adults (R/drugs_caffeine.R): one compartment, Lammers 2017's
# systemic disposition and oral bioavailability for every route, with Csajka
# 2005's oral absorption rate.  Dosed as caffeine (base), or by vein as
# caffeine citrate or caffeine and sodium benzoate.  Drafted by Claude Code,
# 2026-12-06.  Expectations from the sources' tables (Lammers Tables 1 and 3,
# PMID_28229374.pdf; Csajka Table 3, PMID_15752380.pdf; Blanchard and Sawers
# 1983 Table 1) and the labels, not from the drug file.

events <- data.frame(Time = double(), Event = character())

test_that("the published values: CL 6.67 L/h, V 50.5 L, F 0.97, ka 0.064 /min", {
  # switch off: the published values for everyone
  for (p in list(c(70, 170, 35), c(50, 160, 60), c(110, 185, 25))) {
    for (s in c("male", "female")) {
      set <- caffeine(p[1], p[2], p[3], s, adjustToFFM = FALSE)$PK$default
      expect_equal(c(set$cl1 * 60, set$v1), c(6.67, 50.5))
      expect_equal(c(set$ka_PO, set$bioavailability_PO, set$tlag_PO), c(0.064, 0.97, 0))
      expect_equal(c(set$v2, set$v3, set$cl2, set$cl3), c(1, 1, 0, 0))
    }
  }
  # one system for every route
  pk <- getDrugPK("caffeine", 70, 170, 35, "male")
  expect_null(pk$parallelSystems)
  # the half-life: ln 2 x 50.5 / 6.67 = 5.2 h
  expect_equal(round(log(2) * 50.5 / 6.67, 1), 5.2)
  # Csajka's recorded oral contraceptive factor gives the printed 0.038 L/min
  # and 11.7 h (the Discussion; 11.8 h in the Results)
  oc <- CAFFEINE_CSAJKA_CL_F * (1 - CAFFEINE_OC_DECREASE)
  expect_equal(round(oc, 3), 0.038)
  expect_equal(round(log(2) * CAFFEINE_CSAJKA_V_F / oc / 60, 1), 11.7)
})

test_that("the switch on anchors the disposition at Lammers' cohort man", {
  # the cohort's median man (80 kg, 186 cm, 23 years) gets the published values
  cohort <- caffeine(80, 186, 23, "male")$PK$default
  expect_equal(c(cohort$cl1 * 60, cohort$v1), c(6.67, 50.5))
  # anyone else the fat-free-mass ratio to him
  f  <- pkSizeFactors(60, 165, 30, "female", TRUE)
  f0 <- pkSizeFactors(80, 186, 23, "male", TRUE)
  set <- caffeine(60, 165, 30, "female")$PK$default
  expect_equal(set$v1, 50.5 * f$volume / f0$volume)
  expect_equal(set$cl1, 6.67 / 60 * f$clearance / f0$clearance)
  expect_equal(c(set$ka_PO, set$bioavailability_PO), c(0.064, 0.97))   # not scaled
  # the reference man, pinned: 43.3 L and 5.94 L/h
  ref <- caffeine(70, 170, 35, "male")$PK$default
  expect_equal_rounded(43.31362, ref$v1, tolerance = 1e-5)
  expect_equal_rounded(5.944641, ref$cl1 * 60, tolerance = 1e-5)
})

test_that("the engine draws the one-compartment solutions exactly, by vein and by mouth", {
  run <- function(dt) simulateDrugsWithCovariates(dt, events, 80, 186, 23, "male", 600, FALSE,
                                                  adjustToFFM = FALSE)$caffeine$wide
  V <- 50.5; k <- 6.67 / 60 / V; ka <- 0.064
  # a bolus
  w <- run(data.frame(Drug = "caffeine", Time = 0, Dose = 50, Units = "mg"))
  t <- w$Time[w$Time > 0]
  ref <- 50 / V * exp(-k * t)
  expect_lt(max(abs(w$Plasma[w$Time > 0] - ref)) / max(ref), 1e-6)
  # an infusion: 250 mg over an hour
  wi <- run(data.frame(Drug = "caffeine", Time = c(0, 60), Dose = c(250, 0), Units = "mg/hr"))
  r <- 250 / 60
  inf <- ifelse(wi$Time <= 60, r / (k * V) * (1 - exp(-k * wi$Time)),
                r / (k * V) * (1 - exp(-k * 60)) * exp(-k * (wi$Time - 60)))
  expect_lt(max(abs(wi$Plasma - inf)) / max(inf), 1e-6)
  # by mouth: the Bateman function with F 0.97
  wp <- run(data.frame(Drug = "caffeine", Time = 0, Dose = 200, Units = "mg PO"))
  tp <- wp$Time[wp$Time > 0]
  bateman <- 0.97 * 200 * ka / (V * (ka - k)) * (exp(-k * tp) - exp(-ka * tp))
  expect_lt(max(abs(wp$Plasma[wp$Time > 0] - bateman)) / max(bateman), 1e-6)
  # mg/kg PO is mg PO times the weight
  wk <- run(data.frame(Drug = "caffeine", Time = 0, Dose = 2.5, Units = "mg/kg PO"))
  expect_equal(max(wk$Plasma), max(wp$Plasma), tolerance = 1e-6)
})

test_that("the oral curve on the systemic disposition, against Csajka's own oral fit", {
  # Shafer's rule (2026-12-06): the systemic disposition is kept for every
  # route unless it distorts a non-intravenous route badly.  At the reference
  # man, 200 mg by mouth, against Csajka's CL/F 0.083 L/min, V/F 38.6 L and
  # the same ka: 0.81 of the area and 0.86 of the peak, at the same time.
  oral <- function(V, CL, F) {
    k <- CL / V; ka <- 0.064
    tmax <- log(ka / k) / (ka - k)
    c(auc = F * 200 / CL,
      cmax = F * 200 / V * ka / (ka - k) * (exp(-k * tmax) - exp(-ka * tmax)),
      tmax = tmax)
  }
  ref <- caffeine(70, 170, 35, "male")$PK$default
  ratio <- oral(ref$v1, ref$cl1, ref$bioavailability_PO) /
    oral(CAFFEINE_CSAJKA_V_F, CAFFEINE_CSAJKA_CL_F, 1)
  expect_equal(round(unname(ratio), 2), c(0.81, 0.86, 0.98))
})

test_that("both routes against Blanchard and Sawers 1983, which neither source saw", {
  # Blanchard J, Sawers SJA, Eur J Clin Pharmacol 1983;24:93-98, Table 1: ten
  # men of 79.5 kg given 5 mg/kg by vein (infused over 30 min) and by mouth;
  # areas normalized to exactly 5 mg/kg.  No height printed, so the published
  # values (switch off).
  w <- 79.5
  k <- 6.67 / 60 / 50.5
  sim <- function(dt) simulateDrugsWithCovariates(dt, events, w, 180, 21.8, "male", 6000,
                                                  FALSE, adjustToFFM = FALSE)$caffeine$wide
  auc <- function(r) sum(diff(r$Time) * (head(r$Plasma, -1) + tail(r$Plasma, -1)) / 2) +
    r$Plasma[nrow(r)] / k
  iv <- auc(sim(data.frame(Drug = "caffeine", Time = c(0, 30), Dose = c(5 * w * 2, 0),
                           Units = "mg/hr")))
  po <- sim(data.frame(Drug = "caffeine", Time = 0, Dose = 5 * w, Units = "mg PO"))
  # the exact areas, dose (x F) over clearance
  expect_equal(iv, 5 * w / (6.67 / 60), tolerance = 1e-3)   # trapezoids
  expect_equal(auc(po), 0.97 * 5 * w / (6.67 / 60), tolerance = 1e-3)
  # against the measured 4213.8 and 4188.2 mcg.min/mL and the oral peak of
  # 10.0 mcg/mL: within 17% on both areas, the peak 0.68 of theirs
  expect_equal(round(iv / 4213.8, 2), 0.85)
  expect_equal(round(auc(po) / 4188.2, 2), 0.83)
  expect_equal(round(max(po$Plasma) / 10.0, 2), 0.68)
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
