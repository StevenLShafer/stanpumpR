# Cabotegravir (R/drugs_cabotegravir.R): Han 2022, Table 3 and the final
# equations.  Drafted by Claude Code, 2026-11-30.  Expectations are computed
# here from the paper and the Apretude label, not from the drug file.

hanSet <- function(w, bmi, female) {
  list(cl = 0.151 * (w / 76.6)^0.618, v2 = 5.27 * (w / 76.6)^0.702,
       q = 0.507 * (w / 76.6)^0.618, v3 = 2.43 * (w / 76.6)^0.702,
       kaIM = 0.000733 * (if (female) 0.491 else 1) * (bmi / 25.4)^-0.766)
}

test_that("switch off: Table 3 at total weight", {
  for (p in list(list(76.6, 173.66, "male"), list(110, 165, "female"), list(50, 160, "male"))) {
    w <- p[[1]]; h <- p[[2]]; sx <- p[[3]]
    set <- cabotegravir(w, h, 40, sx, adjustToFFM = FALSE)$PK$default
    ref <- hanSet(w, w / (h / 100)^2, sx == "female")
    expect_equal(set$cl1 * 60, ref$cl, tolerance = 1e-12)
    expect_equal(set$v1, ref$v2, tolerance = 1e-12)
    expect_equal(set$cl2 * 60, ref$q, tolerance = 1e-12)
    expect_equal(set$v2, ref$v3, tolerance = 1e-12)
    expect_equal(set$ka_IM * 60, ref$kaIM, tolerance = 1e-12)
    expect_equal(set$ka_PO * 60, 1.41)
    expect_equal(set$bioavailability_PO, 0.756)
    expect_equal(set$bioavailability_IM, 1)
  }
})

test_that("switch on: the weight terms at the pharmacokinetic weight; BMI the patient's", {
  pkW <- pkSizeFactors(110, 165, 40, "female")$pkWeight
  set <- cabotegravir(110, 165, 40, "female")$PK$default
  ref <- hanSet(pkW, 110 / 1.65^2, TRUE)
  expect_equal(set$cl1 * 60, ref$cl, tolerance = 1e-12)
  expect_equal(set$v1, ref$v2, tolerance = 1e-12)
  expect_equal(set$ka_IM * 60, ref$kaIM, tolerance = 1e-12)
})

test_that("Han's own half-lives at the typical subject", {
  halfLives <- function(sx) {
    p <- cabotegravir(76.6, 173.66, 35, sx, adjustToFFM = FALSE)$PK$default
    k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
    s <- k10 + k12 + k21
    beta <- (s - sqrt(s^2 - 4 * k10 * k21)) / 2
    c(oral = log(2) / beta / 60, im = log(2) / p$ka_IM / 60 / 24 / 7)
  }
  expect_equal(round(halfLives("male")[["oral"]], 1), 36.5)     # hours
  expect_equal(round(halfLives("male")[["im"]], 1), 5.6)        # weeks
  expect_equal(round(halfLives("female")[["im"]], 1), 11.5)
})

test_that("the Apretude label's exposures, Table 10", {
  # steady-state AUC over a dosing interval is F x dose / CL
  expect_equal(round(30 * 0.756 / 0.151), 150)   # label 145 mcg.h/mL
  expect_equal(round(600 / 0.151), 3974)          # label 3,764 over 2 months
  # and the engine: 30 mg once daily for 14 days, the last day's area
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- withOutputTimes(seq(13 * 1440, 14 * 1440, by = 5), simulateDrugsWithCovariates(
    data.frame(Drug = "cabotegravir", Time = 0, Dose = 30, Units = "mg PO qd",
               stringsAsFactors = FALSE),
    ev, 76.6, 173.66, 35, "male", 14 * 1440, FALSE, adjustToFFM = FALSE))
  w <- sim$cabotegravir$wide
  day <- w$Time >= 13 * 1440 & w$Time <= 14 * 1440
  auc <- sum(diff(w$Time[day]) * (head(w$Plasma[day], -1) + tail(w$Plasma[day], -1)) / 2) / 60
  expect_equal(auc, 30 * 0.756 / 0.151, tolerance = 0.02)   # near steady state by day 14
})

test_that("a 600 mg injection is absorbed over weeks", {
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- simulateDrugsWithCovariates(
    data.frame(Drug = "cabotegravir", Time = 0, Dose = 600, Units = "mg IM",
               stringsAsFactors = FALSE),
    ev, 76.6, 173.66, 35, "male", 112 * 1440, FALSE, adjustToFFM = FALSE)
  w <- sim$cabotegravir$wide
  tmax <- w$Time[which.max(w$Plasma)] / 1440
  expect_gt(tmax, 3)        # label: median Tmax 7 days
  expect_lt(tmax, 14)
  expect_gt(approx(w$Time, w$Plasma, 56 * 1440)$y, 0.166)   # above the PA-IC90 at 8 weeks
})

test_that("the engine's area after one injection is the dose over CL/F", {
  # AUC(0-inf) = F x dose / CL whatever the absorption rate; a year holds all
  # but exp(-ln 2 x 52 / 5.6) = 0.16% of it in a man
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- simulateDrugsWithCovariates(
    data.frame(Drug = "cabotegravir", Time = 0, Dose = 600, Units = "mg IM",
               stringsAsFactors = FALSE),
    ev, 76.6, 173.66, 35, "male", 365 * 1440, FALSE, adjustToFFM = FALSE)
  w <- sim$cabotegravir$wide
  auc <- sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60
  expect_equal(auc, 600 / 0.151, tolerance = 0.01)
})

test_that("the library row and the long-term list", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "cabotegravir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd", "mg IM"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_true("cabotegravir" %in% LONG_TERM_DRUGS)
})
