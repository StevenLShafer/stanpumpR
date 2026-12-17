# olanzapine: see R/drugs_olanzapine.R (Sun 2021).  Hand-worked pins.

noEvents <- data.frame(Time = numeric(0), Event = character(0))

test_that("the reference patient receives Sun's published values", {
  # 70 kg, 36-year-old man with the switch off: every covariate term is 1
  actual <- olanzapine(70, 170, 36, "male", adjustToFFM = FALSE)
  expected <- list(
      PK = list(default = list(
        v1 = 656, v2 = 225, v3 = 1,
        cl1 = 15.5 / 60, cl2 = 6.15 / 60, cl3 = 0,
        ka_PO = 0.861 / 60, bioavailability_PO = 1, tlag_PO = 0.782 * 60
      )),
      tPeak = 0, MEAC = 0,
      typical = 30, upperTypical = 40, lowerTypical = 20,
      reference = actual$reference
    )
  expect_equal_rounded(actual, expected)
})

test_that("weight, age and sex enter as Sun printed them", {
  x <- olanzapine(100, 170, 60, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(x$v1, 656 * (100 / 70) * (60 / 36)^0.356)
  expect_equal(x$cl1, 15.5 / 60 * (100 / 70)^0.75 * 0.862)
  # Vp and Q carry no covariates in the source
  expect_equal(x$v2, 225)
  expect_equal(x$cl2, 6.15 / 60)
})

test_that("the age term is held at 18 below adulthood, so age 0 cannot zero Vc", {
  # The Patient Profile allows age 0, where (age/36)^0.356 would be 0
  for (age in c(0, 0.5, 5, 17)) {
    x <- olanzapine(20, 110, age, "male", adjustToFFM = FALSE)$PK$default
    expect_equal(x$v1, 656 * (20 / 70) * (18 / 36)^0.356, info = age)
  }
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "olanzapine", Time = 0, Dose = 1, Units = "mg PO"),
    noEvents, 3.5, 50, 0, "male", 600, FALSE
  )$olanzapine$wide
  expect_true(all(is.finite(w$Plasma)))
  expect_gt(max(w$Plasma), 0)
})

test_that("with the switch on the model runs at the pharmacokinetic weight", {
  # 120 kg, 170 cm, 50 y man: pkWeight = 70 x 1.3049067
  x <- olanzapine(120, 170, 50, "male")$PK$default
  expect_equal_rounded(x$v1, 656 * 1.3049067 * (50 / 36)^0.356)
  expect_equal_rounded(x$cl1, 15.5 / 60 * 1.2209126)
  # Vp/F and Q/F take the fat-free-mass factors anchored at Sun's cohort
  # (2026-11-19, the first-principles rule)
  cf <- cohortFactorsIndependent(OLANZAPINE_COHORT)
  expect_equal_rounded(x$v2, 225 * 1.3049067 / cf$volume)
  expect_equal_rounded(x$cl2, 6.15 / 60 * 1.2209126 / cf$clearance)
})

test_that("Vp/F and Q/F: anchored at Sun's cohort, scaled by fat-free mass", {
  # (a) the cohort's typical patients (Table 1: 76.9 kg, BMI 25.5, 36 years;
  # 411 men, 190 women).  Vp/F and Q/F carry no sex term, so the pooled
  # (geometric, by numbers) man and woman receive the published values
  cf <- cohortFactorsIndependent(OLANZAPINE_COHORT)
  expect_equal(round(c(cf$volume, cf$clearance), 4), c(1.0104, 1.0078))
  h <- 100 * sqrt(76.9 / 25.5)
  m <- olanzapine(76.9, h, 36, "male")$PK$default
  f <- olanzapine(76.9, h, 36, "female")$PK$default
  pooled <- function(x, y) exp((411 * log(x) + 190 * log(y)) / 601)
  expect_equal(pooled(m$v2, f$v2), 225)
  expect_equal(pooled(m$cl2, f$cl2), 6.15 / 60)
  # (b) twice the reference fat-free mass: Vp/F x 2 and Q/F x 2^0.75 over the
  # cohort's factors; CL/F and Vc/F keep the source's weight terms (140 kg)
  w <- uniroot(function(w) ffmAlSallami(w, 200, 36, "male") - 2 * FFM_REFERENCE,
               c(70, 400), tol = 1e-12)$root
  big <- olanzapine(w, 200, 36, "male")$PK$default
  expect_equal(big$v2, 225 * 2 / cf$volume)
  expect_equal(big$cl2, 6.15 / 60 * 2^0.75 / cf$clearance)
  expect_equal(big$v1, 656 * 140 / 70)
  expect_equal(big$cl1, 15.5 / 60 * (140 / 70)^0.75)
  # (c) the switch off: as published, at total weight
  off <- olanzapine(w, 200, 36, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(off$v2, 225)
  expect_equal(off$cl2, 6.15 / 60)
  expect_equal(off$v1, 656 * w / 70)
})

test_that("nothing reaches plasma before the 0.782 h lag", {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "olanzapine", Time = 0, Dose = 10, Units = "mg PO"),
    noEvents, 70, 170, 36, "male", 600, FALSE, adjustToFFM = FALSE
  )$olanzapine$wide
  expect_true(all(w$Plasma[w$Time < 46.9] == 0))
  expect_gt(max(w$Plasma[w$Time > 60]), 0)
  # Peak about 5 h after 10 mg, 11 to 13 ng/mL: the label's 10 mg Cmax range
  expect_gt(w$Time[which.max(w$Plasma)], 240)
  expect_lt(w$Time[which.max(w$Plasma)], 360)
})
