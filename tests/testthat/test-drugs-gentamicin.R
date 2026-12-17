# gentamicin: see the header of R/drugs_gentamicin.R for what the model is and what it
# leaves out.  Pins were worked out from the published numbers and the
# fat-free-mass factors by hand (Python), not from the code under test.

test_that("returns the published parameters with the fat-free-mass switch off", {
  weight <- 70
  height <- 171
  age <- 50
  sex <- "male"
  actual <- gentamicin(weight, height, age, sex, adjustToFFM = FALSE)

  expected <- list(
    PK = list(
      default = list(
        v1 = 16.6,
        v2 = 13.4,
        v3 = 1,
        cl1 = 0.082886221,
        cl2 = 0.024666667,
        cl3 = 0
      )
    ),
    tPeak = 0, MEAC = 0, typical = 2, upperTypical = 2, lowerTypical = 0.5,
    reference = actual$reference
  )
  expect_equal_rounded(actual, expected)
})

test_that("scales to fat-free mass for a 120 kg man", {
  # 120 kg, 170 cm, 50 y male: FFM 71.09 kg against the 54.48 kg reference, so
  # size-free volumes x 1.3049067 and clearances x 1.2209126; a covariate the
  # source wrote on weight sees the pharmacokinetic weight 91.34 kg.
  actual <- gentamicin(120, 170, 50, "male")
  expected <- list(
    v1 = 21.66145,
    v2 = 17.485749 / cohortFactorsIndependent(GENTAMICIN_COHORT)$volume,       # Vp anchored (A2-F4)
    v3 = 1,
    cl1 = 0.092418069,
    cl2 = 0.030115845 / cohortFactorsIndependent(GENTAMICIN_COHORT)$clearance,  # Q anchored (A2-F4)
    cl3 = 0
  )
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
})

test_that("Smit's equations are reproduced with de-indexed eGFR", {
  x <- gentamicin(70, 171, 50, "male", adjustToFFM = FALSE)$PK$default
  G <- egfrDeindexed(70, 171, 50, "male")
  expect_equal(x$cl1 * 60, 3.53 * (G / 74))
  expect_equal(x$v1, 16.6); expect_equal(x$v2, 13.4); expect_equal(x$cl2 * 60, 1.48)
  # Weight scales Vc linearly and leaves Vp and Q fixed with the switch off
  y <- gentamicin(140, 171, 50, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(y$v1, 33.2); expect_equal(y$v2, 13.4); expect_equal(y$cl2, x$cl2)
})

test_that("the Pregnant field applies Popovic 2007's ratios (R/pregnancy.R)", {
  # A woman of 30 years, 70 kg, 165 cm, fat-free-mass scaling on.  CL x 3.6/3.41
  # and V1, V2 x 9.05/12.05 (Shafer, 2026-12-02; until then eGFR x 1.5, which
  # gave V1 13.38117788 and CL 0.1102026358).  test-pregnancy.R checks the
  # ratios against the flag off.
  actual <- gentamicin(70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_equal(GENTAMICIN_PREGNANCY_CL, 3.6 / 3.41)
  expect_equal(GENTAMICIN_PREGNANCY_V, 9.05 / 12.05)
  expect_equal_rounded(10.0497643, actual$v1)
  expect_equal_rounded(10.80167371 * GENTAMICIN_PREGNANCY_V /
                         cohortFactorsIndependent(GENTAMICIN_COHORT)$volume,
                       actual$v2)    # Vp anchored at Smit's cohort (A2-F4)
  expect_equal_rounded(1, actual$v3)
  expect_equal_rounded(0.07756197238, actual$cl1)
  expect_equal_rounded(0.02098457399 / cohortFactorsIndependent(GENTAMICIN_COHORT)$clearance,
                       actual$cl2)   # Q anchored at Smit's cohort (A2-F4)
  expect_equal_rounded(0, actual$cl3)
  expect_equal(gentamicin(70, 165, 30, "female")$PK$default,
               gentamicin(70, 165, 30, "female", pregnant = FALSE)$PK$default)
  expect_match(gentamicin(70, 165, 30, "female", pregnant = TRUE)$reference, "Popovic", fixed = TRUE)
  expect_no_match(gentamicin(70, 165, 30, "female")$reference, "Popovic")
})

test_that("pregnancy: a measured creatinine keeps the clearance and still takes the volumes", {
  # The clearance factor is applied only when the creatinine is blank: a
  # pregnant woman's measured creatinine already carries what pregnancy does
  # to the renal estimate.  The volume factor does not depend on it.
  m1 <- gentamicin(70, 165, 30, "female", creatinine = 0.6, pregnant = TRUE)$PK$default
  m0 <- gentamicin(70, 165, 30, "female", creatinine = 0.6, pregnant = FALSE)$PK$default
  expect_identical(m1$cl1, m0$cl1)
  expect_identical(m1$cl2, m0$cl2)
  expect_equal(m1$v1 / m0$v1, GENTAMICIN_PREGNANCY_V)
  expect_equal(m1$v2 / m0$v2, GENTAMICIN_PREGNANCY_V)
  expect_no_match(gentamicin(70, 165, 30, "female", creatinine = 0.6, pregnant = TRUE)$reference,
                  "CL x", fixed = TRUE)
  # and through getDrugPK(), as the app calls it
  p1 <- getDrugPK("gentamicin", 70, 165, 30, SEX_FEMALE, creatinine = 0.6, pregnant = TRUE)
  p0 <- getDrugPK("gentamicin", 70, 165, 30, SEX_FEMALE, creatinine = 0.6)
  expect_equal(p1$PK[[PK_EVENT_DEFAULT]]$v1 / p0$PK[[PK_EVENT_DEFAULT]]$v1, GENTAMICIN_PREGNANCY_V)
  expect_equal(p1$PK[[PK_EVENT_DEFAULT]]$cl1, p0$PK[[PK_EVENT_DEFAULT]]$cl1)
  # with the creatinine blank the clearance factor is applied
  expect_gt(gentamicin(70, 165, 30, "female", pregnant = TRUE)$PK$default$cl1,
            gentamicin(70, 165, 30, "female")$PK$default$cl1)
})

test_that("anchored at Smit's cohort: its typical patient receives the published Q and Vp (A2-F4)", {
  # Table 1: 347 men and 195 women, median 69.5 y, 90 kg, 175 cm.  Q and Vp
  # have no sex term and are anchored at the pooled patient, the cohort's man
  # and woman on the geometric mean; Vc and the renal CL keep their own terms.
  kc <- cohortFactorsIndependent(GENTAMICIN_COHORT)
  expect_equal(kc$volume, 1.0963, tolerance = 1e-3)
  expect_equal(kc$clearance, 1.0714, tolerance = 1e-3)
  m <- gentamicin(90, 175, 69.5, "male")$PK$default
  w <- gentamicin(90, 175, 69.5, "female")$PK$default
  pooled <- function(x, y) exp((347 * log(x) + 195 * log(y)) / 542)
  expect_equal(pooled(m$v2, w$v2), 13.4, tolerance = 1e-9)
  expect_equal(pooled(m$cl2, w$cl2) * 60, 1.48, tolerance = 1e-9)
  # Vc is not anchored: 16.6 L x pharmacokinetic weight / 70
  expect_equal(m$v1, 16.6 * pkSizeFactors(90, 175, 69.5, "male")$pkWeight / 70, tolerance = 1e-9)
  # The switch off is unchanged
  off <- gentamicin(90, 175, 69.5, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(off$v2, 13.4); expect_equal(off$cl2 * 60, 1.48)
  expect_equal(off$v1, 16.6 * 90 / 70)
})
