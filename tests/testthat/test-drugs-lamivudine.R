# Lamivudine (R/drugs_lamivudine.R): Bouazza 2011's two-compartment model,
# Table 1 and the equations of p. 3500.  Drafted by Claude Code, 2026-11-30.
# Expectations are computed here from the paper and the label, not from the
# drug file.

bouazza <- function(w, age, ga = 40) {
  pma <- ga + 52 * age
  mat <- pma^3.02 / (59^3.02 + pma^3.02)
  list(cl = 31 * (w / 70)^0.75 * mat, vc = 76.4 * w / 70,
       q = 5.83 * (w / 70)^0.75, vp = 129 * w / 70)
}

test_that("Bouazza 2011, Table 1, switch off", {
  for (w in c(1, 3.5, 23, 70, 84)) for (a in c(0, 0.5, 7.41, 18)) {
    set <- lamivudine(w, 120, a, "male", adjustToFFM = FALSE)$PK$default
    ref <- bouazza(w, a)
    expect_equal(set$cl1, ref$cl / 60)
    expect_equal(set$v1, ref$vc)
    expect_equal(set$cl2, ref$q / 60)
    expect_equal(set$v2, ref$vp)
  }
  set <- lamivudine(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(set$cl1 * 60, 31, tolerance = 1e-3)
  expect_equal(set$v1, 76.4)
  expect_equal(set$v2, 129)
  expect_equal(set$cl2 * 60, 5.83)
  expect_equal(set$ka_PO, 0.432 / 60)
  expect_equal(set$tlag_PO, 0)
  expect_equal(set$bioavailability_PO, 1)
  expect_equal(set$cl3, 0)
})

test_that("the maturation: PMA50 59 weeks, Hill 3.02, from the gestational age", {
  cl <- function(age, ga = NULL) {
    lamivudine(70, 170, age, "male", adjustToFFM = FALSE,
               gestationalAge = ga)$PK$default$cl1 * 60
  }
  # half the adult value at a PMA of 59 weeks: a term baby 19 weeks old
  expect_equal(cl(19 / 52), 31 / 2)
  # a term birth when the field is blank or NA
  expect_equal(cl(0), cl(0, 40))
  expect_equal(cl(0, NA), cl(0, 40))
  expect_equal(cl(0) / 31, 0.236, tolerance = 1e-3)
  expect_equal(cl(1) / 31, 0.793, tolerance = 1e-3)
  expect_equal(cl(2) / 31, 0.937, tolerance = 1e-3)
  # a 28-week preterm newborn clears far less
  expect_equal(cl(0, 28) / 31, 0.0952, tolerance = 1e-3)
  expect_lt(cl(0, 28), cl(0))
})

test_that("a newborn, a child and an adult, pinned (switch off and on)", {
  neo <- lamivudine(3.5, 50, 0, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(neo$cl1 * 60, 0.7742, tolerance = 1e-3)
  expect_equal(neo$v1, 3.82, tolerance = 1e-3)
  # Table 3: newborns under 1 month, CL 0.26 (0.15-0.36) L/h/kg
  expect_gt(neo$cl1 * 60 / 3.5, 0.15)
  expect_lt(neo$cl1 * 60 / 3.5, 0.36)

  child <- lamivudine(20, 115, 6, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(child$cl1 * 60, 12.06, tolerance = 1e-3)
  # Table 2: children 1-11 years, 4 mg/kg q12h, median AUC(0-24) 12.5 mg.h/L
  expect_equal(8 * 20 / (child$cl1 * 60), 13.27, tolerance = 1e-3)

  adult <- lamivudine(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  # Epivir label: 150 mg twice daily, AUC(0-12) 5.53 mcg.h/mL; the model 4.84
  expect_equal(150 / (adult$cl1 * 60), 4.839, tolerance = 1e-3)

  # switch on: weight is the pharmacokinetic weight
  for (p in list(c(120, 170, 50), c(20, 115, 6), c(3.5, 50, 0))) {
    pkW <- pkSizeFactors(p[1], p[2], p[3], "male")$pkWeight
    on <- lamivudine(p[1], p[2], p[3], "male")$PK$default
    ref <- bouazza(pkW, p[3])
    expect_equal(on$cl1, ref$cl / 60)
    expect_equal(on$v1, ref$vc)
    expect_equal(on$v2, ref$vp)
  }
  # the reference man is the same either way
  expect_equal(lamivudine(70, 170, 35, "male")$PK$default,
               lamivudine(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default)
})

test_that("pregnancy: clearance x 1.22 (Benaboud 2012), nothing else", {
  off <- lamivudine(65, 165, 30, "female")
  on  <- lamivudine(65, 165, 30, "female", pregnant = TRUE)
  expect_equal(on$PK$default$cl1 / off$PK$default$cl1, 1.22)
  for (p in c("v1", "v2", "cl2", "ka_PO")) {
    expect_equal(on$PK$default[[p]], off$PK$default[[p]])
  }
  expect_match(on$reference, "pregnancy: CL/F x 1.22")
  expect_no_match(off$reference, "pregnancy:")
})

test_that("getDrugPK passes the gestational age, and the drug simulates", {
  pk <- getDrugPK("lamivudine", 3.5, 50, 0, "male", gestationalAge = 30)
  expect_equal(pk$PK$default$cl1 * 60,
               bouazza(pkSizeFactors(3.5, 50, 0, "male")$pkWeight, 0, 30)$cl)
  dt <- data.frame(Drug = "lamivudine", Time = 0, Dose = 150, Units = "mg PO")
  events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  w <- simulateDrugsWithCovariates(dt, events, 70, 170, 35, "male", 1440, FALSE,
                                   adjustToFFM = FALSE)$lamivudine$wide
  # Independent: the closed form of a two-compartment model with first-order
  # absorption, from Table 1 at 70 kg (hours)
  ka <- 0.432; V1 <- 76.4; k10 <- 31 / V1; k12 <- 5.83 / V1; k21 <- 5.83 / 129
  s <- k10 + k12 + k21
  al <- (s + sqrt(s^2 - 4 * k10 * k21)) / 2
  be <- (s - sqrt(s^2 - 4 * k10 * k21)) / 2
  cp <- function(t) 150 * ka / V1 * (
    (k21 - al) / ((ka - al) * (be - al)) * exp(-al * t) +
    (k21 - be) / ((ka - be) * (al - be)) * exp(-be * t) +
    (k21 - ka) / ((al - ka) * (be - ka)) * exp(-ka * t))
  ok <- w$Time > 0
  expect_equal(w$Plasma[ok], cp(w$Time[ok] / 60), tolerance = 1e-4)
  expect_true(all(is.finite(w$Plasma)))
  # terminal half-life 18.5 h; a single 150 mg dose peaks at 0.685 mcg/mL at 2.2 h
  expect_equal(round(log(2) / be, 1), 18.5)
  peak <- optimize(cp, c(0, 12), maximum = TRUE)
  expect_equal(round(peak$objective, 3), 0.685)
  expect_equal(max(w$Plasma), peak$objective, tolerance = 0.02)
})

test_that("no band, no effect site", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "lamivudine", ]
  expect_equal(c(row$Lower, row$Typical, row$Upper, row$MEAC, row$endCe), c(0, 0, 0, 0, 0))
  expect_identical(therapeuticRange("lamivudine")$band_status, "none_established")
  expect_equal(lamivudine(70, 170, 40, "male")$tPeak, 0)
})
