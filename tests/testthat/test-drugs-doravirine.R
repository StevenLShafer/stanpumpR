# Doravirine (R/drugs_doravirine.R): Vaddady 2020, Supplemental Table 1.
# Drafted by Claude Code, 2026-11-30.  Expectations are computed here from the
# supplement and the Pifeltro label, not from the drug file.

test_that("switch off: Supplemental Table 1 at total weight", {
  for (p in list(c(75, 175, 34), c(110, 165, 60), c(50, 160, 20))) {
    set <- doravirine(p[1], p[2], p[3], "male", adjustToFFM = FALSE)$PK$default
    expect_equal(set$cl1 * 60, 6.21 * (1 - 0.0054 * (p[3] - 34)), tolerance = 1e-12)
    expect_equal(set$v1, 159 * (1 + 0.00788 * (p[1] - 75)), tolerance = 1e-12)
    expect_equal(set$ka_PO * 60, 1.42)
    expect_equal(set$bioavailability_PO, 1)
    expect_equal(set$cl2, 0)
  }
})

test_that("switch on: the weight term at the pharmacokinetic weight, clearance by fat-free mass", {
  # Al-Sallami's fat-free mass, written out here
  ffm <- function(w, h, a) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) *
    9270 * w / (6680 + 216 * w / (h / 100)^2)
  ratio <- ffm(90, 180, 50) / ffm(70, 170, 35)
  set <- doravirine(90, 180, 50, "male")$PK$default
  expect_equal(set$cl1 * 60, 6.21 * (1 - 0.0054 * 16) * ratio^0.75, tolerance = 1e-10)
  pkW <- pkSizeFactors(90, 180, 50, "male")$pkWeight
  expect_equal(set$v1, 159 * (1 + 0.00788 * (pkW - 75)), tolerance = 1e-12)
})

test_that("the age term floors at 18", {
  at <- function(a) doravirine(40, 150, a, "male", adjustToFFM = FALSE)$PK$default$cl1 * 60
  expect_equal(at(12), at(18))
  expect_equal(at(18), 6.21 * (1 - 0.0054 * (18 - 34)), tolerance = 1e-12)
})

test_that("relative bioavailability steps at 30 and 120 mg", {
  sat <- doravirine(75, 175, 34, "male")$oralSaturation
  expect_equal(oralSaturationFraction(c(10, 29.9, 30, 100, 120, 120.1, 400), sat),
               c(1.20, 1.20, 1, 1, 1, 0.882, 0.882))
  expect_error(validateOralSaturation(list(form = "step", breaks = c(120, 30),
                                           fractions = c(1, 1, 1)), "x"), "step form")
  expect_error(validateOralSaturation(list(form = "step", breaks = 30,
                                           fractions = c(1, 1, 1)), "x"), "step form")
})

test_that("steady state on 100 mg once daily against the Pifeltro label, Table 7", {
  ka <- 1.42; k <- 6.21 / 159; V <- 159; tau <- 24
  css <- function(t) 100 * ka / (V * (ka - k)) *
    (exp(-k * t) / (1 - exp(-k * tau)) - exp(-ka * t) / (1 - exp(-ka * tau)))
  tt <- seq(0, 24, by = 0.01)
  expect_equal(round(100 / 6.21, 1), 16.1)                    # label 16.1 mcg.h/mL
  expect_equal(max(css(tt)), 0.962, tolerance = 0.03)         # label 0.962 mcg/mL
  expect_equal(css(24), 0.396, tolerance = 0.06)              # label 0.396 mcg/mL
  # and the engine, from the dose table, at the source's reference patient
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- withOutputTimes(seq(9 * 1440, 10 * 1440, by = 1), simulateDrugsWithCovariates(
    data.frame(Drug = "doravirine", Time = 0, Dose = 100, Units = "mg PO qd",
               stringsAsFactors = FALSE),
    ev, 75, 175, 34, "male", 10 * 1440, FALSE, adjustToFFM = FALSE))
  w <- sim$doravirine$wide
  day <- w$Time >= 9 * 1440 & w$Time <= 10 * 1440
  expect_equal(max(w$Plasma[day]), max(css(tt)), tolerance = 2e-3)
  auc <- sum(diff(w$Time[day]) * (head(w$Plasma[day], -1) + tail(w$Plasma[day], -1)) / 2) / 60
  expect_equal(auc, 100 / 6.21, tolerance = 0.01)
})

test_that("the engine scales a 200 mg dose by 0.882", {
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  run <- function(dose) simulateDrugsWithCovariates(
    data.frame(Drug = "doravirine", Time = 0, Dose = dose, Units = "mg PO",
               stringsAsFactors = FALSE),
    ev, 75, 175, 34, "male", 2 * 1440, FALSE, adjustToFFM = FALSE)$doravirine$wide
  a <- run(100); b <- run(200)
  expect_equal(max(b$Plasma) / max(a$Plasma), 2 * 0.882, tolerance = 1e-6)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "doravirine", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd", "mg PO bid"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
