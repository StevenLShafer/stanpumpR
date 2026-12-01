# Allopurinol, plotted as oxypurinol (R/drugs_allopurinol.R), Hishe 2023.
events <- data.frame(Time = numeric(0), Event = character(0))
# the creatinine Cockcroft-Gault maps to a clearance, for a 70 kg man of 50
scrFor <- function(crcl, weight = 70, age = 50) (140 - age) * weight / (72 * crcl)

test_that("Table 2 at the reference patient, with the switch off", {
  # CLcr 100 mL/min = 6 L/h and 70 kg: CL/F 0.97 L/h, V/F 49 L
  p <- getDrugPK("allopurinol", 70, 175, 50, "male", adjustToFFM = FALSE,
                 creatinine = scrFor(100))$PK$default
  expect_equal(p$cl1 * 60, 0.97, tolerance = 1e-9)
  expect_equal(p$v1, 49)
  expect_equal(p$ka_PO, 0.993 / 60, tolerance = 1e-6)
  expect_equal(p$tlag_PO, 0)
  expect_equal(c(p$cl2, p$cl3), c(0, 0))
  PK <- getDrugPK("allopurinol", 70, 175, 50, "male")
  expect_equal(c(PK$tPeak, PK$MEAC, PK$typical, PK$upperTypical, PK$lowerTypical),
               rep(0, 5))
})

test_that("the dose basis is the molar reading (Shafer, 2026-12-01)", {
  # 0.9 of the allopurinol molecules become oxypurinol: D mg gives
  # 0.9 D / 136.11 mmol, which is 0.9 D x 152.11/136.11 mg of oxypurinol
  p <- getDrugPK("allopurinol", 70, 175, 50, "male")$PK$default
  expect_equal(p$bioavailability_PO, 0.9 * 152.11 / 136.11)
  expect_equal(round(p$bioavailability_PO, 4), 1.0058)
})

test_that("clearance follows creatinine clearance and weight as fitted", {
  cl <- function(crcl, w = 70)
    getDrugPK("allopurinol", w, 175, 50, "male", adjustToFFM = FALSE,
              creatinine = scrFor(crcl, w))$PK$default$cl1 * 60
  for (crcl in c(30, 60, 120))
    expect_equal(cl(crcl), 0.97 * (crcl * 0.06 / 6)^0.58, tolerance = 1e-9)
  expect_equal(cl(100, 100), 0.97 * (100 / 70)^0.34, tolerance = 1e-9)
  v <- getDrugPK("allopurinol", 100, 175, 50, "male", adjustToFFM = FALSE)$PK$default$v1
  expect_equal(v, 49 * 100 / 70)
  # held within the studied 4.1-167 mL/min: a 40 kg woman of 90 at the
  # Profile's highest creatinine (Cockcroft-Gault 1.6 mL/min), and a 150 kg
  # man of 25 at its lowest (1198 mL/min)
  at <- function(w, age, sex, scr)
    getDrugPK("allopurinol", w, 170, age, sex, adjustToFFM = FALSE,
              creatinine = scr)$PK$default$cl1 * 60
  expect_equal(at(40, 90, SEX_FEMALE, 15),
               0.97 * (4.1 * 0.06 / 6)^0.58 * (40 / 70)^0.34, tolerance = 1e-9)
  expect_equal(at(150, 25, "male", 0.2),
               0.97 * (167 * 0.06 / 6)^0.58 * (150 / 70)^0.34, tolerance = 1e-9)
  # a blank creatinine is an assumed normal value, not impairment
  expect_equal(getDrugPK("allopurinol", 70, 175, 50, "male")$PK$default$cl1,
               getDrugPK("allopurinol", 70, 175, 50, "male",
                         creatinine = SCR_ASSUMED_MALE)$PK$default$cl1)
})

test_that("with the switch on, weight and Cockcroft-Gault at the pharmacokinetic weight", {
  # a 110 kg woman of 60, creatinine 1.1 mg/dL (CodeRabbit on #1115)
  size <- pkSizeFactors(110, 165, 60, SEX_FEMALE, TRUE,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- size$pkWeight
  crcl <- creatinineClearanceCG(pkW, 60, SEX_FEMALE, 1.1)
  p <- getDrugPK("allopurinol", 110, 165, 60, SEX_FEMALE, creatinine = 1.1)$PK$default
  expect_equal(p$v1, 49 * pkW / 70)
  expect_equal(p$cl1 * 60, 0.97 * (crcl * 0.06 / 6)^0.58 * (pkW / 70)^0.34,
               tolerance = 1e-9)
  expect_lt(pkW, 110)                     # fat-free mass, not total weight
  expect_lt(p$v1, getDrugPK("allopurinol", 110, 165, 60, SEX_FEMALE,
                            adjustToFFM = FALSE, creatinine = 1.1)$PK$default$v1)
})

test_that("both switch positions give a usable set at the extremes", {
  for (ffm in c(TRUE, FALSE))
    for (pt in list(c(0.5, 40, 0), c(250, 210, 90), c(70, 170, 35)))
      expect_true(all(vapply(
        getDrugPK("allopurinol", pt[1], pt[2], pt[3], SEX_FEMALE,
                  adjustToFFM = ffm, creatinine = 15)$PK$default[c("v1", "cl1", "ka_PO")],
        function(x) is.finite(x) && x > 0, logical(1))))
})

test_that("300 mg: the one-compartment solution and the ZYLOPRIM label", {
  PK <- getDrugPK("allopurinol", 70, 170, 35, "male", adjustToFFM = FALSE)
  p <- PK$PK$default
  w <- simCpCe(data.frame(Drug = "allopurinol", Time = 0, Dose = 300, Units = "mg PO"),
               events, PK, 48 * 60, FALSE)$wide
  k <- p$cl1 / p$v1; ka <- p$ka_PO
  t <- w$Time
  ref <- 300 * p$bioavailability_PO * ka / (p$v1 * (ka - k)) * (exp(-k * t) - exp(-ka * t))
  expect_lt(max(abs(w$Plasma - ref)) / max(ref), 1e-6)
  # the header's figures: about 5.7 mcg/mL at about 4 h (label: about 6.5
  # mcg/mL at 4.5 h in volunteers)
  expect_equal(max(w$Plasma), 5.66, tolerance = 0.01)
  tmax <- t[which.max(w$Plasma)] / 60
  expect_gt(tmax, 3.5)
  expect_lt(tmax, 4.5)
})

test_that("units: oral, in Other, no band", {
  d <- getDrugDefaults("allopurinol")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO qd", "mg PO bid"))
  expect_equal(d$Category, "Other")
  expect_equal(d$Concentration.Units, "mcg")
})
