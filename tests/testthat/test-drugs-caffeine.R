# Caffeine at every age (R/drugs_caffeine.R): one compartment, Lammers 2017's
# systemic disposition and oral bioavailability for every route, with Csajka
# 2005's oral absorption rate, and a clearance that matures with postmenstrual
# age.  Dosed as caffeine (base), or by vein as caffeine citrate or caffeine
# and sodium benzoate.  Drafted by Claude Code, 2026-12-06; the maturation
# 2026-12-27.  Expectations from the sources' tables (Lammers Tables 1 and 3,
# PMID_28229374.pdf; Csajka Table 3, PMID_15752380.pdf; Blanchard and Sawers
# 1983 Table 1; Charles 2008 Table 2, Thomson 1996 Table 4, Engbers 2021
# Table 2, Pons 1988 Fig. 1B, Aranda 1979's table) and the labels, not from
# the drug file.

events <- data.frame(Time = double(), Event = character())

test_that("the published values: CL 6.67 L/h, V 50.5 L, F 0.97, ka 0.064 /min", {
  # The published values belong to Lammers' own cohort man, which is where they
  # came from, and the fat-free-mass switch does NOTHING for this drug (the
  # header, THE FAT-FREE-MASS SWITCH DOES NOTHING: any boundary between a
  # scaled and an unscaled path made a curve jump, 24.6-fold at term in the
  # version Devin's review of #1477 caught).
  for (ffm in c(TRUE, FALSE)) {
    set <- caffeine(80, 186, 23, "male", adjustToFFM = ffm)$PK$default
    m <- caffeineMaturation(23, NULL)
    expect_equal(c(set$cl1 * 60 / m, set$v1), c(6.67, 50.5))
    expect_equal(m, 1, tolerance = 1e-7)
  }
  for (p in list(c(70, 170, 35), c(50, 160, 60), c(110, 185, 25))) {
    for (s in c("male", "female")) {
      on <- caffeine(p[1], p[2], p[3], s, adjustToFFM = TRUE)$PK$default
      off <- caffeine(p[1], p[2], p[3], s, adjustToFFM = FALSE)$PK$default
      expect_equal(c(off$cl1, off$v1), c(on$cl1, on$v1))
      expect_equal(c(off$ka_PO, off$bioavailability_PO, off$tlag_PO), c(0.064, 0.97, 0))
      expect_equal(c(off$v2, off$v3, off$cl2, off$cl3), c(1, 1, 0, 0))
    }
  }
  # the reference man, scaled from that cohort
  ref <- caffeine(70, 170, 35, "male")$PK$default
  expect_equal(round(c(ref$cl1 * 60, ref$v1), 2), c(5.94, 43.31))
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
  expect_equal(c(cohort$cl1 * 60 / caffeineMaturation(23, NULL), cohort$v1),
               c(6.67, 50.5))
  # anyone else the fat-free-mass ratio to him
  f  <- pkSizeFactors(60, 165, 30, "female", TRUE)
  f0 <- pkSizeFactors(80, 186, 23, "male", TRUE)
  set <- caffeine(60, 165, 30, "female")$PK$default
  expect_equal(set$v1, 50.5 * f$volume / f0$volume)
  expect_equal(set$cl1 / caffeineMaturation(30, NULL),
               6.67 / 60 * f$clearance / f0$clearance)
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
  # areas normalized to exactly 5 mg/kg.  No height printed, so 180 cm is
  # assumed.  These men ARE Lammers' cohort (79.5 kg against its 80), which is
  # why the comparison survives the drug always scaling by fat-free mass: the
  # model gives them 6.51 L/h against the published 6.67, and the agreement is
  # a little BETTER than the published values gave (0.87/0.85/0.70 against
  # 0.85/0.83/0.68).  Anchoring the size at the reference man instead, by
  # weight or by fat-free mass, took both areas to 0.75.
  w <- 79.5
  set <- caffeine(w, 180, 21.8, "male", adjustToFFM = FALSE)$PK$default
  k <- set$cl1 / set$v1
  sim <- function(dt) simulateDrugsWithCovariates(dt, events, w, 180, 21.8, "male", 6000,
                                                  FALSE, adjustToFFM = FALSE)$caffeine$wide
  auc <- function(r) sum(diff(r$Time) * (head(r$Plasma, -1) + tail(r$Plasma, -1)) / 2) +
    r$Plasma[nrow(r)] / k
  iv <- auc(sim(data.frame(Drug = "caffeine", Time = c(0, 30), Dose = c(5 * w * 2, 0),
                           Units = "mg/hr")))
  po <- sim(data.frame(Drug = "caffeine", Time = 0, Dose = 5 * w, Units = "mg PO"))
  # the exact areas, dose (x F) over the clearance these men get
  expect_equal(iv, 5 * w / set$cl1, tolerance = 1e-3)   # trapezoids
  expect_equal(auc(po), 0.97 * 5 * w / set$cl1, tolerance = 1e-3)
  # against the measured 4213.8 and 4188.2 mcg.min/mL and the oral peak of
  # 10.0 mcg/mL: within 15% on both areas, the peak 0.70 of theirs
  expect_equal(round(iv / 4213.8, 2), 0.87)
  expect_equal(round(auc(po) / 4188.2, 2), 0.85)
  expect_equal(round(max(po$Plasma) / 10.0, 2), 0.70)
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

test_that("caffeine is offered by mouth and by vein, in mg of caffeine or a named salt", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "caffeine", ]
  expect_equal(row$Category, "Stimulants")
  u <- unlist(row$Units)
  expect_setequal(unique(doseRoute(u)), c(ROUTE_IV, ROUTE_PO))
  iv <- u[doseRoute(u) == ROUTE_IV]
  # the citrate units include the once-daily forms, which caffeineNeonatal
  # offered until it was retired: the Cafcit maintenance dose (2026-12-27)
  expect_setequal(iv, c("mg", "mg/kg", "mg/hr", "mg/kg/hr", caffeineCitrateUnits,
                        paste(caffeineCitrateUnits, "qd"),
                        caffeineSodiumBenzoateUnits))
  # an oral salt is not offered: oral caffeine is labelled as caffeine
  expect_false(any(grepl("citrate|benzoate", u[doseRoute(u) == ROUTE_PO])))
  expect_equal(c(row$Lower, row$Upper, row$Typical, row$MEAC), c(0, 0, 0, 0))
  pk <- caffeine(70, 170, 35, "male")
  expect_equal(c(pk$tPeak, pk$MEAC, pk$typical), c(0, 0, 0))
})

# --- the clearance maturation (2026-12-27) -----------------------------------
# The factor is re-estimated across six sources, so the tests that matter hold
# it to each source's OWN published equation, written out here from its table.
# A source is evaluated only inside its studied range: Charles' and Engbers'
# clearances are unbounded powers of postnatal age and Thomson's cohort is
# postconceptional age 25-41 weeks at 0.6-2.9 kg, so extrapolating any of them
# is meaningless (it is what first made this factor wrong).

# length from weight, for the fat-free-mass scaling at preterm sizes
caffeineLength <- function(w) 30 + 12.5 * w^0.6
caffeineCL <- function(w, pnaDays, ga = NULL)        # L/h, as the model gives it
  caffeine(w, caffeineLength(w), pnaDays / 365.25, "male",
           adjustToFFM = TRUE, gestationalAge = ga)$PK$default$cl1 * 60

test_that("the maturation factor is bounded, and 1 for every adult", {
  expect_equal(c(CAFFEINE_MATURATION_PMA50, CAFFEINE_MATURATION_HILL), c(60.1, 5.41))
  # in (0, 1) at every gestational age the Patient Profile accepts, at birth
  for (ga in seq(MIN_GESTATIONAL_AGE, MAX_GESTATIONAL_AGE)) {
    m <- caffeineMaturation(0, ga)
    expect_gt(m, 0)
    expect_lt(m, 1)
  }
  expect_equal(round(caffeineMaturation(0, MIN_GESTATIONAL_AGE), 6), 0.004334)
  # 1 for an adult, so no adult value moved
  for (a in c(18, 23, 35, 60, 90)) expect_equal(caffeineMaturation(a, NULL), 1,
                                                tolerance = 1e-6)
  expect_lt(1 - caffeineMaturation(35, NULL), 1e-8)
  # a blank gestational age is a term birth, and NA is blank
  expect_equal(caffeineMaturation(0.5, NULL), caffeineMaturation(0.5, 40))
  expect_equal(caffeineMaturation(0.5, NA), caffeineMaturation(0.5, 40))
  # rising with both ages, and never reaching 1
  pna <- seq(0, 2, by = 0.05)
  expect_true(all(diff(caffeineMaturation(pna, 40)) > 0))
  expect_true(all(diff(sapply(22:44, function(g) caffeineMaturation(0, g))) > 0))
  expect_true(all(caffeineMaturation(pna, 28) < caffeineMaturation(pna, 40)))
})

test_that("clearance matches each preterm source inside its own studied range", {
  ratio <- function(pna, w, ga, published)
    caffeineCL(w, pna, ga) / published
  # Charles 2008 Table 2: CL = 0.167 (WT/70)^0.75 (PNA/12)^0.358 L/h.
  # 110 infants born < 30 wk (GA 27.6), current weight 992 g, PNA 1-45 d.
  charles <- sapply(c(2, 5, 9, 12, 18, 25, 35, 45), function(d)
    ratio(d, 0.992, 27.6, 0.167 * (0.992 / 70)^0.75 * (d / 12)^0.358))
  expect_equal_rounded(1.017, exp(mean(log(charles))), tolerance = 1e-3)
  expect_true(all(charles > 0.88 & charles < 1.30))
  # Thomson 1996 Table 4 / abstract: CL = 0.14 WT + 0.0024 PNA L/day, n = 80,
  # postconceptional age 25-41 wk, 0.6-2.9 kg, 80% of samples PNA < 46 d
  thomson <- sapply(c(5, 12, 23, 34, 46), function(d) {
    w <- stats::approx(c(0, 46), c(1.0, 2.0), d)$y
    ratio(d, w, 30, (0.14 * w + 0.0024 * d) / 24) })
  expect_equal_rounded(1.461, exp(mean(log(thomson))), tolerance = 1e-3)
  # Engbers 2021 Table 2: CL = 9.99 (PNA/23)^0.505 mL/h at birth weight 0.8 kg,
  # n = 39, GA 24.0-28.0.  It sits about 36% below the factor across its whole
  # range; Shafer's decision of 2026-12-27 was to leave it in and record that.
  engbers <- sapply(c(5, 10, 16, 23, 32, 45, 61), function(d)
    ratio(d, 0.95, 25.6, 9.99e-3 * (d / 23)^0.505))
  expect_equal_rounded(0.633, exp(mean(log(engbers))), tolerance = 1e-3)
  expect_true(all(engbers < 1))
  # Lee 2002, this library's caffeineNeonatal: the two models now agree where
  # they overlap, having differed 42-fold at 1.1 kg before the factor
  lee <- sapply(c(7, 11, 14, 17, 21), function(d) {
    w <- stats::approx(c(0, 21), c(1.0, 1.6), d)$y
    caffeineCL(w, d, 28.9) /
      (caffeineNeonatal(w, caffeineLength(w), d / 365.25, "male",
                        TRUE)$PK$default$cl1 * 60) })
  expect_equal_rounded(1.103, exp(mean(log(lee))), tolerance = 1e-3)
  expect_true(all(lee > 0.93 & lee < 1.30))
})

test_that("clearance matches Pons 1988 and Aranda 1979, which carry the transition", {
  # Pons 1988 Fig. 1B: CL/kg = 0.127 - 0.173 exp(-0.0176 PNA) L/kg/h, 21 infants
  # of mean GA 36.75 wk.  Its own curve is zero at PNA 17.6 d and negative
  # before, so it cannot serve as a factor itself and is used from 28 d.
  expect_lt(0.127 - 0.173 * exp(-0.0176 * 17), 0)
  pons <- sapply(c(30, 45, 60, 90, 120, 180, 250, 365), function(d) {
    w <- stats::approx(c(0, 30, 60, 90, 180, 270, 365),
                       c(3.3, 4.5, 5.6, 6.4, 7.9, 8.9, 9.6), d)$y
    caffeineCL(w, d, 36.75) / ((0.127 - 0.173 * exp(-0.0176 * d)) * w) })
  expect_equal_rounded(0.648, exp(mean(log(pons))), tolerance = 1e-3)
  # Aranda 1979, 7 infants sampled 30 min to 72 h, gestational age not reported
  # so read as a term birth; its 5-6 month band is excluded (one of its two
  # infants was on phenytoin and phenobarbitone, both CYP1A2 inducers)
  aranda <- c(caffeineCL(5.0, 53, 40) / (0.0315 * 5.0),
              caffeineCL(6.6, 114, 40) / (0.1046 * 6.6))
  expect_equal_rounded(0.890, exp(mean(log(aranda))), tolerance = 1e-3)
  # on CLEARANCE Pons and Aranda agree at 3-4.5 months, which is why the factor
  # is fitted to them; on HALF-LIFE they appear not to, because Aranda's mean
  # half-life and mean rate constant are not reciprocals (26.3 h against
  # 0.039 /h, and 14.2 h against 0.094 /h)
  expect_equal(round((0.127 - 0.173 * exp(-0.0176 * 114)) * 1000, 1), 103.7)
  expect_equal(0.1046 * 1000, 104.6)
  expect_gt(abs(0.693 / 26.3 - 0.039), 0.01)
  expect_gt(abs(0.693 / 14.2 - 0.094), 0.04)
})

test_that("Le Guennec 1985 is a recorded check, not a fitted source", {
  # It prints half-lives and NO volume, weight or clearance, so it constrains
  # clearance divided by volume and never clearance.  Read through this model's
  # own volume it sits about a factor of 2 away, which the header records.
  lg <- mapply(function(pca, thalf, w) {
    pna <- (pca - 30) * 365.25 / 52
    set <- caffeine(w, caffeineLength(w), pna / 365.25, "male", TRUE,
                    gestationalAge = 30)$PK$default
    (set$cl1 * 60) / (0.693 / thalf * set$v1) },
    c(32, 36.5, 40.5, 44.5, 48.5, 52.5, 56.5, 61),
    c(97.9, 89.1, 61.7, 40, 30, 12, 11.8, 6.7),
    c(1.5, 2.0, 2.7, 3.4, 4.2, 5.0, 5.8, 6.6))
  expect_equal_rounded(2.000, exp(mean(log(lg))), tolerance = 1e-3)
  expect_true(all(lg > 1.22 & lg < 2.79))
})

test_that("volume takes no age term, and needs none", {
  # Pons found volume independent of both ages at 0.784 L/kg; Lee's model gives
  # 0.87 at 1.1 kg, Charles' 0.839 typical, Aranda's 0.813-1.120.  The
  # fat-free-mass scaling alone covers the preterm end with no age term.
  vPerKg <- function(w, pnaDays, ga = NULL)
    caffeine(w, caffeineLength(w), pnaDays / 365.25, "male", TRUE,
             gestationalAge = ga)$PK$default$v1 / w
  expect_equal_rounded(0.824, vPerKg(1.0, 14, 28), tolerance = 1e-3)
  expect_equal_rounded(0.790, vPerKg(1.5, 30, 28), tolerance = 1e-3)
  # no age term at all: the volume depends on size, never on age
  expect_equal(vPerKg(5.6, 61, 40), vPerKg(5.6, 365, 40))
  expect_equal(vPerKg(5.6, 61, 28), vPerKg(5.6, 61, 40))
})

test_that("the preterm warning does not contradict the maturation", {
  # The app warns above the plot when an adult model was carried to a child
  # under 5 by size alone, saying its clearance has "no maturation of the liver
  # or kidneys".  caffeine HAS one since 2026-12-27, so it belongs on
  # PEDIATRIC_SCALING_OWN_MATURATION; leaving it off told the user there was no
  # maturation while the Gestational age at birth field visibly moved the curve
  # (Devin's live-preview QA of PR 1470).
  expect_true("caffeine" %in% PEDIATRIC_SCALING_OWN_MATURATION)
  expect_false(pediatricScalingFlag("caffeine", NULL, recorded = TRUE))
  expect_false(isTRUE(getDrugPK("caffeine", 1.1, 38, 14 / 365.25, "male",
                                gestationalAge = 28)$adultScalingInChild))
  # the list still works for a model that really has no maturation term
  expect_true(pediatricScalingFlag("acetaminophen", NULL, recorded = TRUE))
  expect_false("acetaminophen" %in% PEDIATRIC_SCALING_OWN_MATURATION)
})

test_that("the help page describes a model that spans every age", {
  page <- readLines(system.file("app-help", "drugs", "caffeine.md",
                                package = "stanpumpR"), warn = FALSE)
  text <- paste(page, collapse = "\n")
  # it said "Caffeine for adults is one compartment" and told the reader the
  # model "should not be used for infants", which is what it now does
  expect_false(grepl("Caffeine for adults is one compartment", text, fixed = TRUE))
  expect_false(grepl("should not be used for infants", text, fixed = TRUE))
  # the maturation, its equation and the six sources are on the page
  expect_true(grepl("Clearance matures with age", text, fixed = TRUE))
  expect_true(grepl("PMA^5.41 / (60.1^5.41 + PMA^5.41)", text, fixed = TRUE))
  for (source in c("Charles 2008", "Thomson 1996", "Engbers 2021", "Lee 2002",
                   "Pons 1988", "Aranda 1979"))
    expect_true(grepl(source, text, fixed = TRUE), info = source)
  # and what is weak in it, which is the part a clinician needs
  expect_true(grepl("60 to 85 weeks if Pons is left out", text, fixed = TRUE))
  expect_true(grepl("reports no body weights", text, fixed = TRUE))
})

# -----------------------------------------------------------------------------
# caffeineNeonatal's retirement (Steven L. Shafer, 2026-12-27)
# -----------------------------------------------------------------------------

test_that("caffeineNeonatal is retired, on the piperacillin pattern", {
  dd <- getDrugDefaultsGlobal()
  # no longer offered anywhere a user could dose it
  expect_false(isDosableDrug("caffeineNeonatal", dd))
  for (illicit in c(FALSE, TRUE))
    expect_false("caffeineNeonatal" %in% visibleDrugNames(illicit, dd))
  expect_false("caffeineNeonatal" %in% startupDrugChoices()$Drug)
  expect_false("caffeineNeonatal" %in% apiDrugCatalog(allowIllicit = TRUE)$Drug)
  # but the model, its row and its page stay, as piperacillin's do
  expect_true("caffeineNeonatal" %in% dd$Drug)
  expect_true(is.function(caffeineNeonatal))
  expect_true(file.exists(system.file("app-help", "drugs", "caffeineNeonatal.md",
                                      package = "stanpumpR")))
  # and caffeine took over its units, so a saved case can be re-entered
  units <- as.character(unlist(dd$Units[dd$Drug == "caffeine"]))
  expect_true(all(c("mg citrate", "mg/kg citrate",
                    "mg citrate qd", "mg/kg citrate qd") %in% units))
})

test_that("a link naming caffeineNeonatal opens as caffeine, unchanged and said", {
  dd <- getDrugDefaultsGlobal()
  r <- restoredDoseTable(list(Drug = c("caffeineNeonatal", "caffeineNeonatal"),
                              Time = c("0", "1440"), Dose = c("20", "5"),
                              Units = c("mg/kg citrate", "mg/kg citrate qd")), dd)
  kept <- nzchar(r$table$Drug)
  expect_identical(unique(r$table$Drug[kept]), "caffeine")
  # the dose basis is the same (CAFFEINE_BASE_PER_CITRATE for both), so neither
  # the number nor the unit moves -- unlike piperacillin, which converts at 9/8
  expect_identical(r$table$Dose[kept], c("20", "5"))
  expect_identical(r$table$Units[kept], c("mg/kg citrate", "mg/kg citrate qd"))
  expect_true(any(grepl("caffeineNeonatal has been retired", r$notes)))
  # a clinician reopening a saved case is told the curve is not identical
  expect_true(any(grepl("1.10", r$notes, fixed = TRUE)))
})

test_that("the band is apnea of prematurity's below term, and none above", {
  band <- function(...) {
    X <- getDrugPK("caffeine", ...)
    c(X$lowerTypical, X$typical, X$upperTypical)
  }
  apnea <- unlist(CAFFEINE_APNEA_BAND[c("lower", "typical", "upper")],
                  use.names = FALSE)
  expect_equal(apnea, c(5, 12.5, 20))
  # below term postmenstrual age
  expect_equal(band(1.1, 38, 14 / 365.25, "male", gestationalAge = 28), apnea)
  expect_equal(band(2.0, 45, 56 / 365.25, "male", gestationalAge = 28), apnea)
  expect_equal(band(0.6, 32, 0, "female", gestationalAge = MIN_GESTATIONAL_AGE), apnea)
  # at or above it, nothing: an adult must not be shown an apnea target
  for (p in list(list(3.5, 50, 0, "male", gestationalAge = GESTATIONAL_AGE_TERM),
                 list(7.5, 67, 0.5, "male"),
                 list(15, 95, 3, "female"),
                 list(70, 170, 35, "male")))
    expect_equal(do.call(band, p), c(0, 0, 0))
  # the registry records the window and says whom it is for
  r <- therapeuticRange("caffeine")
  expect_identical(r$band_status, "library_band_in_population")
  expect_equal(c(r$lower, r$typical, r$upper), c(5, 12.5, 20))
  expect_true(grepl("below term postmenstrual age", r$notes, fixed = TRUE))
})

test_that("the model's band overrides the library row for caffeine and nothing else", {
  # getDrugPK() reads a model's `band` in place of the library row.  It is a
  # field of its own BECAUSE most models already return lowerTypical/
  # upperTypical/typical as dead values and four have gone stale against the
  # row they shadow: reading those would have drawn hydromorphone's band a
  # thousandfold low (0.0012-0.003 against 1.2-3) and wiped oliceridine's and
  # remimazolam's.  This holds the override to caffeine alone.
  dd <- getDrugDefaultsGlobal()
  drugs <- dd$Drug[!is.na(dd$Category) & nzchar(dd$Category)]
  moved <- character(0)
  for (d in drugs) {
    X <- try(suppressWarnings(getDrugPK(d, 70, 170, 35, "male")), silent = TRUE)
    if (inherits(X, "try-error")) next
    row <- dd[dd$Drug == d, ]
    got <- suppressWarnings(as.numeric(c(X$lowerTypical, X$upperTypical, X$typical)))
    csv <- suppressWarnings(as.numeric(c(row$Lower, row$Upper, row$Typical)))
    if (!isTRUE(all.equal(got, csv))) moved <- c(moved, d)
  }
  # at the reference adult, caffeine's own band is the row's too (none), so no
  # drug at all should differ from its library row here
  expect_identical(moved, character(0))
  # the stale returned values are still there, and still dead
  hydro <- hydromorphone(70, 170, 35, "male")
  expect_equal(hydro$lowerTypical, 0.0012)
  expect_equal(as.numeric(dd$Lower[dd$Drug == "hydromorphone"]), 1.2)
  expect_equal(as.numeric(getDrugPK("hydromorphone", 70, 170, 35, "male")$lowerTypical), 1.2)
})
