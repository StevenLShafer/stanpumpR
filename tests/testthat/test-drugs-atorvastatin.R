# atorvastatin: see R/drugs_atorvastatin.R (Stillemans 2022, Table 3).
noEvents <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 3 with the switch off: the published apparent parameters", {
  actual <- atorvastatin(70, 170, 35, "male", adjustToFFM = FALSE)
  expected <- list(
    PK = list(default = list(
      v1 = 1960, v2 = 3900, v3 = 1,
      cl1 = 535 / 60, cl2 = 1690 / 60, cl3 = 0,
      ka_PO = 2.5 / 60, bioavailability_PO = 1, tlag_PO = 0
    )),
    tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "Stillemans 2022 (70 ambulatory adults taking atorvastatin 5-80 mg daily, ",
      "Brussels, with two rich support datasets): two compartments, apparent oral ",
      "parameters, CL/F 535 L/h (SLCO1B1 521TT), Vc/F 1960 L, Vp/F 3900 L, Q/F ",
      "1690 L/h, ka 2.5/h (fixed); no other covariates; dose as labelled ",
      "(atorvastatin); SLCO1B1, the active hydroxy metabolites, hepatic impairment ",
      "and interacting drugs not represented; concentration only. ",
      "https://doi.org/10.1111/cts.13185"
    )
  )
  expect_equal_rounded(actual, expected)
  # The switch off ignores size: no covariate, fixed published values
  expect_equal(atorvastatin(120, 190, 70, "female", adjustToFFM = FALSE)$PK,
               actual$PK)
})

test_that("scales to fat-free mass for a 120 kg man, anchored at Stillemans' cohort", {
  # 120 kg, 170 cm, 50 y male: volumes x 1.3049067, clearances x 1.2209126
  # against the reference man (docs/adding-a-drug.md), divided by the cohort's
  # factors (NCD-RisC heights and the cohort's BMI, see the header)
  anchor <- cohortFactorsIndependent(ATORVASTATIN_COHORT)
  actual <- atorvastatin(120, 170, 50, "male")
  expected <- list(
    v1 = 1960 * 1.3049067 / anchor$volume, v2 = 3900 * 1.3049067 / anchor$volume,
    cl1 = 535 / 60 * 1.2209126 / anchor$clearance,
    cl2 = 1690 / 60 * 1.2209126 / anchor$clearance
  )
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
  # absorption does not scale
  expect_equal(actual$PK$default$ka_PO, 2.5 / 60)
})

test_that("the cohort's typical man and woman receive the published values", {
  # Each sex at its NCD-RisC height and the cohort's BMI; the anchor is their
  # geometric mean, so each is within the man-woman spread of 535 L/h
  man <- atorvastatin(81.2, 176.7, 53.8, "male")$PK$default$cl1 * 60
  woman <- atorvastatin(69.2, 163.2, 53.8, "female")$PK$default$cl1 * 60
  expect_equal(sqrt(man * woman), 535, tolerance = 1e-6)
})

test_that("a single oral dose matches a numerical solution of Table 3", {
  PK <- getDrugPK("atorvastatin", 70, 170, 35, "male", adjustToFFM = FALSE)
  dose <- 20
  w <- simCpCe(data.frame(Drug = "atorvastatin", Time = 0, Dose = dose, Units = "mg PO"),
               noEvents, PK, 2880, FALSE)$wide
  # Stillemans Table 3, written out independently of the model function
  k10 <- 535 / 1960 / 60; k12 <- 1690 / 1960 / 60; k21 <- 1690 / 3900 / 60
  ka <- 2.5 / 60
  f <- function(A) c(-ka * A[1], ka * A[1] - (k10 + k12) * A[2] + k21 * A[3],
                     k12 * A[2] - k21 * A[3])
  h <- 0.01
  tt <- seq(0, 2880 + h, by = h)
  A <- c(dose, 0, 0)
  cp <- numeric(length(tt))
  for (j in seq_along(tt)) {
    cp[j] <- A[2] / 1960 * 1000
    k1 <- f(A); k2 <- f(A + h / 2 * k1); k3 <- f(A + h / 2 * k2); k4 <- f(A + h * k3)
    A <- A + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  ref <- approx(tt, cp, w$Time)$y
  expect_lt(max(abs(w$Plasma - ref)) / max(ref), 1e-3)
  # The peak the header records: 0.62 h, 5.45 ng/mL after 20 mg (earlier than
  # the label's 1 to 2 h, ka being fixed at 2.5 /h).  The time is read from the
  # dense reference; the plot's own time line has no point exactly there.
  expect_equal(tt[which.max(cp)] / 60, 0.62, tolerance = 0.01)
  expect_equal(max(cp), 5.45, tolerance = 0.001)
  expect_equal(max(w$Plasma), 5.45, tolerance = 0.01)
  expect_true(all(is.na(w$`Effect Site`)))
})

test_that("20 mg daily: the steady-state AUC over a day is 20000 / 535", {
  PK <- getDrugPK("atorvastatin", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "atorvastatin", Time = 0, Dose = 20, Units = "mg PO qd"),
               noEvents, PK, 10 * MINS_PER_DAY, FALSE)$wide
  last <- w$Time >= 9 * MINS_PER_DAY
  t <- w$Time[last]; cp <- w$Plasma[last]
  auc <- sum(diff(t) * (head(cp, -1) + tail(cp, -1)) / 2) / 60
  expect_equal(auc, 20000 / 535, tolerance = 0.005)
  # the trough the header records
  expect_equal(cp[length(cp)], 0.46, tolerance = 0.02)
})

test_that("terminal half-life 8.7 h from Table 3", {
  k10 <- 535 / 1960; k12 <- 1690 / 1960; k21 <- 1690 / 3900
  a <- k10 + k12 + k21
  beta <- (a - sqrt(a^2 - 4 * k10 * k21)) / 2
  expect_equal(log(2) / beta, 8.73, tolerance = 0.002)
})

test_that("units: oral only, apparent parameters", {
  expect_equal(getDrugDefaults("atorvastatin")$Units[[1]], c("mg PO", "mg PO qd"))
  expect_equal(getDrugDefaults("atorvastatin")$Category, "Other")
  expect_equal(atorvastatin(70, 170, 35, "male")$PK$default$bioavailability_PO, 1)
})
