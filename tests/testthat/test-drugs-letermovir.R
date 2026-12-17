# Letermovir (R/drugs_letermovir.R): Prohn 2021, Table 3, the HSCT-recipient
# model.  Drafted by Claude Code, 2026-12-01.  Expectations are computed here
# from the paper and the Prevymis label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
letRun <- function(dt, days = 12)
  simulateDrugsWithCovariates(dt, ev, 70, 170, 50, "male", days * 1440, FALSE,
                              adjustToFFM = FALSE)$letermovir$wide
oral <- data.frame(Drug = "letermovir", Time = 0, Dose = 480, Units = "mg PO qd",
                   stringsAsFactors = FALSE)
# the intravenous form: 480 mg infused over 1 hour each day, as the label gives it
iv <- data.frame(Drug = "letermovir", Time = rep((0:11) * 1440, each = 2) + c(0, 60),
                 Dose = c(480, 0), Units = "mg/hr", stringsAsFactors = FALSE)
aucDay <- function(w, day) {
  s <- w$Time >= (day - 1) * 1440 & w$Time <= day * 1440
  sum(diff(w$Time[s]) * (head(w$Plasma[s], -1) + tail(w$Plasma[s], -1)) / 2) / 60
}

test_that("switch off: Table 3, HSCT recipients without ciclosporin", {
  for (race in c(RACE_DEFAULT, RACE_ASIAN_JAPANESE)) {
    l <- letermovir(70, 170, 50, "male", adjustToFFM = FALSE, race = race)$PK$default
    expect_equal(c(l$cl1 * 60, l$v1, l$cl2 * 60), c(4.84, 19.7, 1.54))
    expect_equal(l$v2, 25.8 * (if (race == RACE_DEFAULT) 1 else 0.609))
    expect_equal(c(l$ka_PO * 60, l$bioavailability_PO, l$tlag_PO), c(0.150, 0.346, 0.674 * 60))
    expect_equal(c(l$v3, l$cl3), c(1, 0))
  }
})

test_that("switch on: the fat-free-mass factors anchored at Prohn's cohort", {
  # a patient like the cohort's typical man and woman (75 kg, 51 years, at
  # their NCD-RisC heights) receives about the published values
  m <- letermovir(75, 176.7, 51, "male")$PK$default
  f <- letermovir(75, 162.7, 51, "female")$PK$default
  wmean <- function(a, b) exp((209 * log(a) + 190 * log(b)) / 399)
  expect_equal(wmean(m$cl1, f$cl1) * 60, 4.84, tolerance = 1e-10)
  expect_equal(wmean(m$v1, f$v1), 19.7, tolerance = 1e-10)
  # and a larger patient more
  big <- letermovir(110, 180, 51, "male")$PK$default
  expect_gt(big$cl1, m$cl1)
  cohort <- cohortFactorsIndependent(list(groups = list(
    list(weight = 75, height = 176.7, age = 51, men = 209, women = 0),
    list(weight = 75, height = 162.7, age = 51, men = 0, women = 190))))
  size <- pkSizeFactors(110, 180, 51, "male", TRUE, legacyVolume = 1, legacyClearance = 1)
  expect_equal(big$cl1 * 60, 4.84 * size$clearance / cohort$clearance, tolerance = 1e-8)
  expect_equal(big$v2, 25.8 * size$volume / cohort$volume, tolerance = 1e-8)
})

test_that("480 mg once daily against the Prevymis label's Table 12", {
  # steady state, oral: F x dose / CL = 0.346 x 480 / 4.84 x 1000 = 34,314;
  # label median 34,400 ng.h/mL.  IV: 480 / 4.84 = 99,174; label 100,000.
  po <- aucDay(letRun(oral), 12)
  iv <- aucDay(letRun(iv), 12)
  expect_equal(po, 0.346 * 480 / 4.84 * 1000, tolerance = 5e-3)
  expect_equal(iv, 480 / 4.84 * 1000, tolerance = 5e-3)
  expect_lt(abs(po / 34400 - 1), 0.02)
  expect_lt(abs(iv / 100000 - 1), 0.02)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "letermovir", ]
  expect_setequal(unlist(row$Units), c("mg/hr", "mg PO", "mg PO qd"))
  expect_identical(row$Concentration.Units, "ng")
  expect_identical(row$Category, "Other")
})
