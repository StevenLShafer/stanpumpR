# Abacavir (R/drugs_abacavir.R): Tikiso 2022, Table 4.  Drafted by Claude
# Code, 2026-11-30.  Expectations are computed here from the paper and the
# Ziagen label, not from the drug file.

mat <- function(ageYears) {
  pma <- ageYears * 12 + 9
  pma^2.57 / (8.10^2.57 + pma^2.57)
}

test_that("switch off: Table 4 at total weight, with maturation", {
  for (p in list(c(9.8, 80, 2.1), c(70, 170, 35), c(3, 50, 0.1), c(110, 180, 60))) {
    set <- abacavir(p[1], p[2], p[3], "male", adjustToFFM = FALSE)$PK$default
    s <- p[1] / 9.8
    expect_equal(set$cl1 * 60, 10.7 * s^0.75 * mat(p[3]), tolerance = 1e-12)
    expect_equal(set$v1, 11.0 * s, tolerance = 1e-12)
    expect_equal(set$cl2 * 60, 1.10 * s^0.75, tolerance = 1e-12)
    expect_equal(set$v2, 3.33 * s, tolerance = 1e-12)
    expect_equal(set$ka_PO * 60, 2.29)
    expect_equal(set$bioavailability_PO, 1)
  }
})

test_that("switch on: the weight terms at the pharmacokinetic weight", {
  pkW <- pkSizeFactors(110, 165, 40, "female")$pkWeight
  set <- abacavir(110, 165, 40, "female")$PK$default
  expect_equal(set$v1, 11.0 * pkW / 9.8, tolerance = 1e-12)
  expect_equal(set$cl1 * 60, 10.7 * (pkW / 9.8)^0.75 * mat(40), tolerance = 1e-12)
})

test_that("maturation: 90% at 10 months, held at 0.1 years below it", {
  expect_equal(round(mat(10 / 12), 2), 0.90)
  # the source's text says 54% at birth; Equation 1 with 9 months gives 57%
  expect_equal(round(mat(0), 3), 0.567)
  # below the youngest child studied the age term is held at 0.1 years
  cl <- function(a) abacavir(3, 50, a, "male", adjustToFFM = FALSE)$PK$default$cl1 * 60
  expect_equal(cl(0), cl(0.1))
  expect_equal(cl(0), 10.7 * (3 / 9.8)^0.75 * mat(0.1), tolerance = 1e-12)
  expect_gt(cl(0.5), cl(0.1))
})

test_that("the transit chain: an Erlang of shape 13 with the source's mean transit time", {
  tc <- abacavir(70, 170, 35, "male")$transitChain
  expect_identical(tc$n, 14L)
  expect_equal(13 / tc$ktr, 6.24)      # minutes
  expect_equal(tc$kMetabolic, 0)
})

test_that("steady state on 300 mg twice daily against the Ziagen label", {
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- withOutputTimes(seq(6 * 1440, 6 * 1440 + 720, by = 1), simulateDrugsWithCovariates(
    data.frame(Drug = "abacavir", Time = 0, Dose = 300, Units = "mg PO bid",
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", 7 * 1440, FALSE, adjustToFFM = FALSE))
  w <- sim$abacavir$wide
  d <- w$Time >= 6 * 1440 & w$Time <= 6 * 1440 + 720
  auc <- sum(diff(w$Time[d]) * (head(w$Plasma[d], -1) + tail(w$Plasma[d], -1)) / 2) / 60
  cl70 <- 10.7 * (70 / 9.8)^0.75 * mat(35)
  expect_equal(auc, 300 / cl70, tolerance = 1e-3)
  expect_equal(auc, 6.02, tolerance = 0.07)              # label 6.02 mcg.h/mL
  expect_equal(max(w$Plasma[d]), 2.34, tolerance = 0.01) # label 3.0 +/- 0.89
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "abacavir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid", "mg PO qd", "mg/kg PO",
                                       "mg/kg PO bid", "mg/kg PO qd"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
