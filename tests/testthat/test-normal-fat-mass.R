# The normal-fat-mass form of the size scaling (R/pkSizeFactors.R).
#
#   NFM = FFM + Ffat x (weight - FFM)       Holford and Anderson 2017;
#                                           Equation 2 of O'Hanlon 2023
#   volume factor    = NFM / NFM of the reference man, at the same Ffat
#   clearance factor = (NFM / NFM of the reference man)^0.75
#
# Ffat = 0, the default, is the fat-free-mass scaling the library had before
# the form was written, and the first block holds it to that bit for bit.
# The pinned values were worked by hand (Python) from the formulas and the
# fat-free masses test-pkSizeFactors.R pins, not from this code:
#   120 kg, 170 cm, 50 y man: FFM 71.08506 kg; reference man 54.47521 kg
#   Ffat 0.5: NFM 95.54253, reference 62.237605, ratio 1.535125
#   Ffat 0.3: NFM 85.759542, reference 59.132647, ratio^0.75 1.321574

# The fat-free mass, written out again so that nothing here leans on the
# function under test
ffmIndependent <- function(weight, height, age, male) {
  bmi <- weight / (height / 100)^2
  if (male) (0.88 + 0.12 / (1 + (age / 13.4)^(-12.7))) * 9270 * weight / (6680 + 216 * bmi)
  else (1.11 - 0.11 / (1 + (age / 7.1)^(-1.1))) * 9270 * weight / (8780 + 244 * bmi)
}

test_that("with the default Ffat the factors are the fat-free-mass factors, bit for bit", {
  reference <- ffmIndependent(70, 170, 35, TRUE)
  patients <- expand.grid(weight = c(0.8, 3.5, 20, 45, 70, 120, 250),
                          height = c(45, 110, 150, 170, 200),
                          age = c(0, 0.5, 5, 13, 35, 90),
                          sex = c("male", "female"), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(patients))) {
    p <- patients[i, ]
    f <- pkSizeFactors(p$weight, p$height, p$age, p$sex)
    # Bit for bit against the expression pkSizeFactors() used before the form:
    # the package's own fat-free mass over FFM_REFERENCE, and that to the 0.75
    before <- ffmAlSallami(p$weight, p$height, p$age, p$sex) / FFM_REFERENCE
    expect_identical(f$volume, before)
    expect_identical(f$clearance, before^0.75)
    # and against the formulas written out again here, which round differently
    # in the last bit (1 - 1.11 is not -0.11 exactly), so to 1e-12
    ffm <- ffmIndependent(p$weight, p$height, p$age, p$sex == "male")
    expect_equal(f$volume, ffm / reference, tolerance = 1e-12)
    expect_equal(f$clearance, (ffm / reference)^0.75, tolerance = 1e-12)
    # naming the default changes nothing
    expect_identical(pkSizeFactors(p$weight, p$height, p$age, p$sex,
                                   ffatVolume = 0, ffatClearance = 0), f)
  }
  expect_identical(normalFatMass(71.08506, 120), 71.08506)
})

test_that("an Ffat of 1 is total body weight", {
  for (w in c(3.5, 20, 60, 120, 250)) for (sex in c("male", "female")) {
    f <- pkSizeFactors(w, 165, 40, sex, ffatVolume = 1, ffatClearance = 1)
    expect_equal(f$volume, w / 70, tolerance = 1e-12)
    expect_equal(f$clearance, (w / 70)^0.75, tolerance = 1e-12)
  }
  expect_equal(normalFatMass(71.08506, 120, 1), 120)
})

test_that("an Ffat between 0 and 1 gives the hand-worked factors", {
  f <- pkSizeFactors(120, 170, 50, "male", ffatVolume = 0.5, ffatClearance = 0.3)
  expect_equal_rounded(f$volume, 1.535125)
  expect_equal_rounded(f$clearance, 1.321574)
  expect_equal_rounded(normalFatMass(71.08506, 120, 0.5), 95.54253)
  # a woman of the reference man's weight and height, who has more fat than he has
  expect_equal_rounded(pkSizeFactors(70, 170, 50, "female", ffatVolume = 0.5)$volume, 0.9213165)
})

test_that("the volumes' Ffat and the clearances' Ffat are independent", {
  plain <- pkSizeFactors(120, 170, 50, "male")
  v <- pkSizeFactors(120, 170, 50, "male", ffatVolume = 0.5)
  cl <- pkSizeFactors(120, 170, 50, "male", ffatClearance = 0.3)
  expect_equal_rounded(v$volume, 1.535125)
  expect_identical(v$clearance, plain$clearance)
  expect_equal_rounded(cl$clearance, 1.321574)
  expect_identical(cl$volume, plain$volume)
})

test_that("the reference man's factors are exactly 1 at any Ffat", {
  for (ffat in c(0, 0.2, 0.5, 1, 1.5, -0.5)) {
    f <- pkSizeFactors(70, 170, 35, "male", ffatVolume = ffat, ffatClearance = ffat)
    expect_identical(f$volume, 1)
    expect_identical(f$clearance, 1)
  }
})

test_that("a patient with more fat than the reference man rises with Ffat, from fat-free mass to weight", {
  ffat <- c(0, 0.25, 0.5, 0.75, 1)
  v <- vapply(ffat, function(x) pkSizeFactors(120, 170, 50, "male", ffatVolume = x)$volume, numeric(1))
  expect_true(all(diff(v) > 0))
  expect_equal_rounded(v[1], 1.304907)
  expect_equal(v[5], 120 / 70, tolerance = 1e-12)
  # and a negative Ffat, fat counting against size, takes it below fat-free mass
  expect_equal_rounded(pkSizeFactors(120, 170, 50, "male", ffatVolume = -0.2)$volume, 1.193338)
})

test_that("fat-free mass and the pharmacokinetic weight do not move with Ffat", {
  plain <- pkSizeFactors(120, 170, 50, "male")
  f <- pkSizeFactors(120, 170, 50, "male", ffatVolume = 0.7, ffatClearance = 0.4)
  expect_identical(f$ffm, plain$ffm)
  expect_identical(f$ffmReference, plain$ffmReference)
  expect_identical(f$pkWeight, plain$pkWeight)
  expect_equal_rounded(f$pkWeight, 91.34347)
})

test_that("the switch off is the model's published scaling, whatever the Ffat", {
  off <- pkSizeFactors(120, 170, 50, "male", adjustToFFM = FALSE, legacyVolume = 1)
  expect_identical(pkSizeFactors(120, 170, 50, "male", adjustToFFM = FALSE, legacyVolume = 1,
                                 ffatVolume = 0.5, ffatClearance = 1), off)
  expect_identical(off$volume, 1)
})

test_that("an Ffat that is not one finite number is refused, and so is a normal fat mass of 0 or less", {
  for (bad in list(NA_real_, c(0, 1), "0.5", Inf, NULL, NaN)) {
    expect_error(pkSizeFactors(120, 170, 50, "male", ffatVolume = bad), "ffatVolume must be one finite number")
    expect_error(pkSizeFactors(120, 170, 50, "male", ffatClearance = bad), "ffatClearance must be one finite number")
  }
  # the reference man's 15.5 kg of fat at Ffat -4 leaves him a normal fat mass of -7.6 kg
  expect_error(pkSizeFactors(120, 170, 50, "male", ffatVolume = -4), "both must be above 0")
  expect_error(pkSizeFactors(120, 170, 50, "male", ffatClearance = -4), "ffatClearance = -4")
})

test_that("a cohort anchored on a normal fat mass gives its own typical patient the published values", {
  k <- cohortSizeFactors(100, 50, men = 12, women = 0, height = 175,
                         ffatVolume = 0.5, ffatClearance = 0.3)
  f <- pkSizeFactors(100, 175, 50, "male", TRUE, cohort = k, ffatVolume = 0.5, ffatClearance = 0.3)
  expect_equal(f$volume, 1, tolerance = 1e-12)
  expect_equal(f$clearance, 1, tolerance = 1e-12)
  expect_identical(k$ffatVolume, 0.5)
  expect_identical(k$ffatClearance, 0.3)
  # its factors are the cohort man's own, on that normal fat mass
  m <- pkSizeFactors(100, 175, 50, "male", ffatVolume = 0.5, ffatClearance = 0.3)
  expect_equal(k$volume, m$volume, tolerance = 1e-12)
  expect_equal(k$clearance, m$clearance, tolerance = 1e-12)
  # and a mixed cohort is still the weighted geometric mean of its man and its woman
  mixed <- cohortSizeFactors(81, 45, men = 3, women = 1, bmi = 28, ffatVolume = 0.5)
  h <- 100 * sqrt(81 / 28)
  man <- pkSizeFactors(81, h, 45, "male", ffatVolume = 0.5)
  woman <- pkSizeFactors(81, h, 45, "female", ffatVolume = 0.5)
  expect_equal(mixed$volume, (man$volume^3 * woman$volume)^(1 / 4), tolerance = 1e-12)
  expect_equal(mixed$clearance, (man$clearance^3 * woman$clearance)^(1 / 4), tolerance = 1e-12)
})

test_that("a cohort computed on one normal fat mass is refused for a patient sized on another", {
  plain <- cohortSizeFactors(100, 50, men = 12, women = 0, height = 175)
  fatty <- cohortSizeFactors(100, 50, men = 12, women = 0, height = 175, ffatVolume = 0.5)
  expect_error(pkSizeFactors(100, 175, 50, "male", cohort = plain, ffatVolume = 0.5),
               "pass the same values to cohortSizeFactors")
  expect_error(pkSizeFactors(100, 175, 50, "male", cohort = fatty),
               "pass the same values to cohortSizeFactors")
  expect_error(pkSizeFactors(100, 175, 50, "male", cohort = plain, ffatClearance = 0.3),
               "pass the same values to cohortSizeFactors")
  # the switch off does not read the cohort, so it does not compare them
  expect_identical(pkSizeFactors(100, 175, 50, "male", FALSE, legacyVolume = 1, cohort = fatty)$volume, 1)
  # a cohort list written before the form, with no Ffat in it, is a cohort at 0
  old <- plain[c("volume", "clearance", "age")]
  expect_identical(pkSizeFactors(100, 175, 50, "male", cohort = old),
                   pkSizeFactors(100, 175, 50, "male", cohort = plain))
  expect_error(pkSizeFactors(100, 175, 50, "male", cohort = old, ffatVolume = 0.5),
               "pass the same values to cohortSizeFactors")
})

test_that("cohortSexSizeFactors() carries the cohort's Ffat", {
  cohort <- list(weight = 80, height = 170, age = 50, men = 3, women = 7,
                 ffatVolume = 0.5, ffatClearance = 0.3)
  expect_equal(cohortSexSizeFactors(cohort, SEX_FEMALE),
               cohortSizeFactors(80, 50, 0, 1, height = 170, ffatVolume = 0.5, ffatClearance = 0.3))
  expect_identical(cohortSexSizeFactors(cohort, SEX_MALE)$ffatVolume, 0.5)
  # without them it is the cohort at fat-free mass, as before
  expect_equal(cohortSexSizeFactors(cohort[1:5], SEX_FEMALE),
               cohortSizeFactors(80, 50, 0, 1, height = 170))
})

test_that("no library model passes an Ffat yet", {
  # When a drug adopts a published Ffat, name it here and in
  # docs/weight-adjustment.md (*The normal-fat-mass form*), which says none does.
  adopted <- character(0)
  original <- normalFatMassRatio
  seen <- new.env()
  current <- NULL
  local_mocked_bindings(normalFatMassRatio = function(ffm, weight, ffat, name) {
    if (!identical(ffat, 0) && !is.null(current)) assign(current, TRUE, envir = seen)
    original(ffm, weight, ffat, name)
  })
  obese <- helpReferencePatients()[4, ]
  drugs <- getDrugDefaultsGlobal()$Drug
  for (d in drugs[!isGasDrug(drugs)]) {
    current <- d
    helpDrugModelOutput(d, obese, adjustToFFM = TRUE)
  }
  expect_setequal(ls(seen), adopted)
})
