# amlodipine: see R/drugs_amlodipine.R (Courlet 2021, Table 2).
noEvents <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 2 with the switch off: the published apparent parameters", {
  actual <- amlodipine(70, 170, 35, "male", adjustToFFM = FALSE)
  expected <- list(
    PK = list(default = list(
      v1 = 1000, v2 = 1, v3 = 1,
      cl1 = 17.0 / 60, cl2 = 0, cl3 = 0,
      ka_PO = 0.69 / 60, bioavailability_PO = 1, tlag_PO = 0.87 * 60
    )),
    tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "Courlet 2021 (55 adults living with HIV taking amlodipine 2.5-10 mg daily, ",
      "Swiss HIV Cohort Study): one compartment, apparent oral parameters, ",
      "CL/F 17.0 L/h, V/F 1000 L, ka 0.69/h, lag 0.87 h; no covariates (age, sex, ",
      "weight and creatinine clearance tested); dose as labelled (amlodipine); ",
      "age, hepatic insufficiency and interacting drugs not represented, so a young ",
      "adult's exposure is overstated; concentration only. ",
      "https://doi.org/10.1007/s00228-020-03060-2"
    )
  )
  expect_equal_rounded(actual, expected)
  # The switch off ignores size: no covariate, fixed published values
  expect_equal(amlodipine(120, 190, 70, "female", adjustToFFM = FALSE)$PK,
               actual$PK)
})

test_that("scales to fat-free mass for a 120 kg man, anchored at Courlet's cohort", {
  # 120 kg, 170 cm, 50 y male: volumes x 1.3049067, clearances x 1.2209126
  # against the reference man (docs/adding-a-drug.md), divided by the cohort's
  # factors (NCD-RisC heights at the cohort's weight, see the header)
  anchor <- cohortFactorsIndependent(AMLODIPINE_COHORT)
  actual <- amlodipine(120, 170, 50, "male")
  expected <- list(
    v1 = 1000 * 1.3049067 / anchor$volume,
    cl1 = 17.0 / 60 * 1.2209126 / anchor$clearance
  )
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
  # absorption and lag do not scale
  expect_equal(actual$PK$default$ka_PO, 0.69 / 60)
  expect_equal(actual$PK$default$tlag_PO, 0.87 * 60)
})

test_that("the cohort's typical man and woman bracket the published values", {
  # The anchor is the geometric mean of the man and the woman, weighted by
  # their numbers (41 and 14)
  man <- amlodipine(79, 174.6, 61, "male")$PK$default$cl1 * 60
  woman <- amlodipine(79, 162.2, 61, "female")$PK$default$cl1 * 60
  expect_equal(exp((41 * log(man) + 14 * log(woman)) / 55), 17.0, tolerance = 1e-6)
})

test_that("a single 5 mg dose matches the closed form of Table 2", {
  PK <- getDrugPK("amlodipine", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "amlodipine", Time = 0, Dose = 5, Units = "mg PO"),
               noEvents, PK, 4 * MINS_PER_DAY, FALSE)$wide
  # Courlet Table 2, written out independently of the model function:
  # one compartment, first-order absorption after the lag
  ka <- 0.69 / 60; k <- 17.0 / 1000 / 60; lag <- 0.87 * 60
  cp <- function(t) {
    s <- pmax(t - lag, 0)
    5 * ka / (1000 * (ka - k)) * (exp(-k * s) - exp(-ka * s)) * 1000
  }
  ref <- cp(w$Time)
  expect_lt(max(abs(w$Plasma - ref)) / max(ref), 1e-6)
  # The peak the header records: 4.55 ng/mL at 6.37 h, inside the label's 6-12 h
  tPeak <- lag + log(ka / k) / (ka - k)
  expect_equal(tPeak / 60, 6.37, tolerance = 0.001)
  expect_equal(cp(tPeak), 4.55, tolerance = 0.002)
  # nothing before the lag
  expect_true(all(w$Plasma[w$Time < lag] == 0))
  expect_true(all(is.na(w$`Effect Site`)))
})

test_that("5 mg daily: steady state against Courlet's own simulation (Table 3)", {
  PK <- getDrugPK("amlodipine", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "amlodipine", Time = 0, Dose = 5, Units = "mg PO qd"),
               noEvents, PK, 21 * MINS_PER_DAY, FALSE)$wide
  last <- w$Time >= 20 * MINS_PER_DAY
  t <- w$Time[last]; cp <- w$Plasma[last]
  auc <- sum(diff(t) * (head(cp, -1) + tail(cp, -1)) / 2) / 60
  # AUC over a dosing interval at steady state is dose / CL
  expect_equal(auc, 5000 / 17.0, tolerance = 0.005)
  # Table 3's medians: peak 13.6, trough (24 h after a dose) 10.2 ng/mL; the
  # model 13.97 and 10.33
  expect_equal(max(cp), 13.97, tolerance = 0.005)
  expect_equal(cp[length(cp)], 10.33, tolerance = 0.005)
  # The lowest concentration is not at the dose: it falls on through the
  # 0.87 h lag before the next dose is absorbed, to 10.18 ng/mL
  w2 <- simCpCe(data.frame(Drug = "amlodipine", Time = 0, Dose = 5, Units = "mg PO qd"),
                noEvents, PK, 21 * MINS_PER_DAY + 120, FALSE)$wide
  atLag <- approx(w2$Time, w2$Plasma, 21 * MINS_PER_DAY + 0.87 * 60)$y
  expect_equal(atLag, 10.18, tolerance = 0.002)
  expect_lt(atLag, cp[length(cp)])
})

test_that("half-life 40.8 h, inside the label's 30-50 h", {
  expect_equal(log(2) * 1000 / 17.0, 40.8, tolerance = 0.001)
})

test_that("units: oral only, apparent parameters, an antihypertensive", {
  expect_equal(getDrugDefaults("amlodipine")$Units[[1]], c("mg PO", "mg PO qd"))
  expect_equal(getDrugDefaults("amlodipine")$Category, "Antihypertensives")
  expect_equal(amlodipine(70, 170, 35, "male")$PK$default$bioavailability_PO, 1)
})
