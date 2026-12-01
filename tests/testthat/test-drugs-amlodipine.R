# amlodipine: see R/drugs_amlodipine.R (Song 2013, Supplemental Table S4).
noEvents <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table S4 with the switch off: the published apparent parameters", {
  actual <- amlodipine(70, 170, 35, "male", adjustToFFM = FALSE)
  expected <- list(
    PK = list(default = list(
      v1 = 1060 * (70 / 91.47)^0.285, v2 = 465, v3 = 1,
      cl1 = 23.4 * (35 / 50.9)^-0.349 / 60, cl2 = 26.6 / 60, cl3 = 0,
      ka_PO = 0.215 / 60, bioavailability_PO = 1, tlag_PO = 0.315 * 60
    )),
    tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "Song 2013 (1927 healthy volunteers and adults with hypertension, the ",
      "olmesartan/amlodipine/hydrochlorothiazide programmes): two compartments, ",
      "apparent oral parameters, CL/F 23.4 L/h x (age/50.9)^-0.349, Vc/F 1060 L x ",
      "(weight/91.47 kg)^0.285 (the reference weight not printed: the pooled mean), ",
      "Vp/F 465 L, Q/F 26.6 L/h, ka 0.215/h, lag 0.315 h; dose as labelled ",
      "(amlodipine); hepatic insufficiency and interacting drugs not represented; ",
      "concentration only. https://doi.org/10.1002/cpdd.17"
    )
  )
  expect_equal_rounded(actual, expected)
  # The source's own covariates, age on CL/F and weight on Vc/F, act with the
  # switch off; nothing else depends on size
  other <- amlodipine(120, 190, 70, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(other$v1, 1060 * (120 / 91.47)^0.285)
  expect_equal(other$cl1, 23.4 * (70 / 50.9)^-0.349 / 60)
  expect_equal(other[c("v2", "cl2", "ka_PO", "tlag_PO")],
               actual$PK$default[c("v2", "cl2", "ka_PO", "tlag_PO")])
})

test_that("scales to fat-free mass for a 120 kg man, anchored at Song's cohort", {
  # 120 kg, 170 cm, 50 y male: volumes x 1.3049067, clearances x 1.2209126
  # against the reference man (docs/adding-a-drug.md), divided by the cohort's
  # factors (NCD-RisC heights, see the header); Vc/F keeps the source's own
  # weight term at the FFM-equivalent weight and takes nothing more
  anchor <- cohortFactorsIndependent(AMLODIPINE_COHORT)
  actual <- amlodipine(120, 170, 50, "male")
  pkW <- 70 * 1.3049067
  expected <- list(
    v1 = 1060 * (pkW / 91.47)^0.285,
    v2 = 465 * 1.3049067 / anchor$volume,
    cl1 = 23.4 * (50 / 50.9)^-0.349 / 60 * 1.2209126 / anchor$clearance,
    cl2 = 26.6 / 60 * 1.2209126 / anchor$clearance
  )
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
  # absorption and lag do not scale
  expect_equal(actual$PK$default$ka_PO, 0.215 / 60)
  expect_equal(actual$PK$default$tlag_PO, 0.315 * 60)
})

test_that("the age term floors at 18 and lowers clearance with age", {
  cl <- function(age) amlodipine(70, 170, age, "male", adjustToFFM = FALSE)$PK$default$cl1
  expect_equal(cl(0), cl(18))
  expect_true(is.finite(cl(0)))
  # the label's 40-60% larger AUC in the elderly: 75 against 28 years
  expect_equal(cl(28) / cl(75), (75 / 28)^0.349, tolerance = 1e-12)
  expect_gt(cl(28) / cl(75), 1.40)
  expect_lt(cl(28) / cl(75), 1.60)
})

test_that("a single 5 mg dose matches a numerical solution of Table S4", {
  PK <- getDrugPK("amlodipine", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "amlodipine", Time = 0, Dose = 5, Units = "mg PO"),
               noEvents, PK, 6 * MINS_PER_DAY, FALSE)$wide
  # Song Table S4, written out independently of the model function
  vc <- 1060 * (70 / 91.47)^0.285; vp <- 465
  cl <- 23.4 * (35 / 50.9)^-0.349 / 60; q <- 26.6 / 60
  k10 <- cl / vc; k12 <- q / vc; k21 <- q / vp
  ka <- 0.215 / 60; lag <- 0.315 * 60
  f <- function(A) c(-ka * A[1], ka * A[1] - (k10 + k12) * A[2] + k21 * A[3],
                     k12 * A[2] - k21 * A[3])
  h <- 0.5
  tt <- seq(0, 6 * MINS_PER_DAY, by = h)
  A <- c(0, 0, 0)
  cp <- numeric(length(tt))
  for (j in seq_along(tt)) {
    if (abs(tt[j] - lag) < h / 2) A[1] <- A[1] + 5
    cp[j] <- A[2] / vc * 1000
    k1 <- f(A); k2 <- f(A + h / 2 * k1); k3 <- f(A + h / 2 * k2); k4 <- f(A + h * k3)
    A <- A + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  ref <- approx(tt, cp, w$Time)$y
  expect_lt(max(abs(w$Plasma - ref)) / max(ref), 1e-3)
  # The peak the header records: 3.29 ng/mL at 9.6 h, inside the label's 6-12 h
  expect_equal(tt[which.max(cp)] / 60, 9.6, tolerance = 0.01)
  expect_equal(max(cp), 3.29, tolerance = 0.002)
  # nothing before the lag
  expect_true(all(w$Plasma[w$Time < lag] == 0))
  expect_true(all(is.na(w$`Effect Site`)))
})

test_that("5 mg daily: the steady-state AUC over a day is 5000 / CL", {
  PK <- getDrugPK("amlodipine", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "amlodipine", Time = 0, Dose = 5, Units = "mg PO qd"),
               noEvents, PK, 21 * MINS_PER_DAY, FALSE)$wide
  last <- w$Time >= 20 * MINS_PER_DAY
  t <- w$Time[last]; cp <- w$Plasma[last]
  auc <- sum(diff(t) * (head(cp, -1) + tail(cp, -1)) / 2) / 60
  expect_equal(auc, 5000 / (23.4 * (35 / 50.9)^-0.349), tolerance = 0.005)
  # the peak the header records
  expect_equal(max(cp), 8.75, tolerance = 0.005)
})

test_that("terminal half-life inside the label's 30-50 h for a young adult", {
  half <- function(age, wt) {
    p <- amlodipine(wt, 170, age, "male", adjustToFFM = FALSE)$PK$default
    k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
    a <- k10 + k12 + k21
    log(2) / ((a - sqrt(a^2 - 4 * k10 * k21)) / 2) / 60
  }
  expect_equal(half(35, 70), 42.4, tolerance = 0.002)
  expect_equal(half(28, 70), 39.7, tolerance = 0.002)
  expect_equal(half(61, 79), 51.3, tolerance = 0.002)
})

test_that("units: oral only, apparent parameters, an antihypertensive", {
  expect_equal(getDrugDefaults("amlodipine")$Units[[1]], c("mg PO", "mg PO qd"))
  expect_equal(getDrugDefaults("amlodipine")$Category, "Antihypertensives")
  expect_equal(amlodipine(70, 170, 35, "male")$PK$default$bioavailability_PO, 1)
})
