test_that("returns the published parameters with total-body-weight scaling", {
  weight <- 70
  height <- 171
  age <- 50
  sex <- "male"
  # The switch off gives Ihmsen 2001's racemic column exactly, per kilogram:
  # Vc 0.21 L/kg and CL 14.8 mL/kg/min with fixed rate constants.
  actual <- ketamine(weight, height, age, sex, adjustToFFM = FALSE)

  expected <- list(
    PK = list(
      default = list(
        v1 = 14.7,
        v2 = 25.861111,
        v3 = 112.546875,
        cl1 = 1.036,
        cl2 = 1.3965,
        cl3 = 0.7203
      )
    ),
    tPeak = 3,
    MEAC = 0,
    typical = 0.12,
    upperTypical = 0.16,
    lowerTypical = 0.1,
    reference = "Ihmsen H et al., Clin Pharmacol Ther 2001;70(5):431-438. https://pubmed.ncbi.nlm.nih.gov/11719729/"
  )
  expect_equal_rounded(actual, expected)
})

test_that("scales to fat-free mass for a 120 kg man", {
  # 120 kg, 170 cm, 50 y male: FFM 71.09 kg against the 54.48 kg reference, so
  # volumes x 1.3049067 and clearances x 1.3049067^0.75 = 1.2209126 (worked out
  # from the Al-Sallami formula by hand, not from the code under test).
  actual <- ketamine(120, 170, 50, "male")
  expected <- list(
        v1 = 19.182128,
        v2 = 33.746337,
        v3 = 146.863171,
        cl1 = 1.264865,
        cl2 = 1.705004,
        cl3 = 0.879423
  )
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
})

test_that("the constants reproduce Ihmsen's separately printed quantities", {
  # Table II prints Vss and the three half-lives as well as Vc, CL and the four
  # rate constants.  The model is built from the latter six, so the former four
  # are an INDEPENDENT check on the transcription: a mistyped rate constant
  # moves a half-life.  Printed (racemic column, printed 435): Vss 2.18 L/kg,
  # t1/2 alpha 2.9 min, beta 24.4 min, gamma 196 min, CL 14.8 mL/kg/min.
  s <- ketamine(70, 170, 40, "male", adjustToFFM = FALSE)$PK$default

  expect_equal(s$cl1 / 70 * 1000, 14.8, tolerance = 1e-6)       # CL, mL/kg/min
  expect_equal((s$v1 + s$v2 + s$v3) / 70, 2.18, tolerance = 0.005)  # Vss, L/kg

  K <- matrix(c(-(s$cl1 + s$cl2 + s$cl3) / s$v1, s$cl2 / s$v2, s$cl3 / s$v3,
                s$cl2 / s$v1, -s$cl2 / s$v2, 0,
                s$cl3 / s$v1, 0, -s$cl3 / s$v3), 3, 3, byrow = TRUE)
  halfLives <- sort(log(2) / -Re(eigen(K)$values))
  expect_equal(halfLives, c(2.9, 24.4, 196), tolerance = 0.02)
})

test_that("the recorded disagreement with Domino's measured data still holds", {
  # Ihmsen replaced Domino 1984 on 2026-11-30 (Shafer).  The drug file states
  # where this model is weak, and those statements are checked here so that a
  # later parameter change cannot leave the header describing a model the code
  # no longer produces.
  #
  # Domino 1984, Table I, placebo (n = 8): mean VENOUS plasma ketamine, ng/mL,
  # after 2.2 mg/kg over 1 min, in the PLACEBO arm (Domino's other arm had
  # diazepam premedication and is not used here or by the old model).  Ihmsen's
  # model is not fitted to these and is not expected to reproduce them; the
  # point is the SHAPE of the disagreement, which is what the two designs
  # predict -- an infusion sampled every 3 minutes cannot resolve the mixing
  # volume, and Ihmsen's 40 ng/mL assay limit and 180-minute window cannot
  # support Domino's 24-hour tail.
  obs <- data.frame(
    t = c(1, 2, 3, 4, 5, 10, 20, 30, 60, 120, 240, 300, 360, 480, 720, 1440),
    c = c(27600, 6370, 3600, 2280, 1910, 1270, 826, 610, 372, 288, 158, 116,
          86.2, 45.9, 30.4, 8.14))
  s <- ketamine(70, 170, 40, "male", adjustToFFM = FALSE)$PK$default
  K <- matrix(c(-(s$cl1 + s$cl2 + s$cl3) / s$v1, s$cl2 / s$v2, s$cl3 / s$v3,
                s$cl2 / s$v1, -s$cl2 / s$v2, 0,
                s$cl3 / s$v1, 0, -s$cl3 / s$v3), 3, 3, byrow = TRUE)
  e <- eigen(K)
  a <- Re(e$vectors[1, ] * solve(e$vectors)[, 1]) / s$v1   # unit-bolus, 1/L
  l <- -Re(e$values)
  rate <- 2.2 * 70 * 1000   # ug/min for 1 min; ug/L = ng/mL
  pred <- sapply(obs$t, function(t)
    sum(rate * a / l * (1 - exp(-l * min(t, 1))) * exp(-l * max(t - 1, 0))))
  ratio <- pred / obs$c

  # "within 20% from 20 to 60 minutes"
  expect_true(all(abs(ratio[obs$t >= 20 & obs$t <= 60] - 1) < 0.20))
  # "1.7-2.3 times high at 3-5 minutes"
  expect_true(all(ratio[obs$t >= 3 & obs$t <= 5] > 1.7))
  expect_true(all(ratio[obs$t >= 3 & obs$t <= 5] < 2.3))
  # "0.19 times the 24-hour mean"
  expect_equal(unname(ratio[obs$t == 1440]), 0.194, tolerance = 0.01)
  # "a root-mean-square log error of 0.63"
  expect_equal(sqrt(mean(log(ratio)^2)), 0.63, tolerance = 0.01)
})
