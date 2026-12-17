# The probability of target attainment (R/targetAttainment.R)

noEvents <- data.frame(Time = numeric(0), Event = character(0))
cefazolinDose <- function(times, mg = 2000)
  data.frame(Drug = "cefazolin", Time = times, Dose = mg, Units = "mg",
             stringsAsFactors = FALSE)

test_that("a drug with no read variability, or the wrong structure, gives a reason", {
  # no row at all
  expect_match(targetAttainmentProblem("propofol"), "no between-patient variability")
  # a row that has not been read in its source
  testthat::local_mocked_bindings(pkVariabilityTable = function() data.frame(
    drug = "propofol", parameter = "cl1", value = 30, scale = "cv_percent",
    printed_as = "", source = "s", pmid = 1, verification = "pending_verification",
    notes = "", stringsAsFactors = FALSE))
  expect_match(targetAttainmentProblem("propofol"), "has not yet been read")
})

test_that("a structure that cannot take per-parameter multipliers is refused", {
  # phenytoin's elimination is saturable, so individualizeModel()'s
  # per-parameter multipliers do not describe it; pkParameterProblem() is the
  # same gate the Simulation API's pkMultipliers use
  X <- getDrugPK("phenytoin", 70, 170, 35, "male", getDrugDefaults("phenytoin"))
  expect_match(pkParameterProblem(X), "saturable")
  testthat::local_mocked_bindings(pkVariabilityTable = function() data.frame(
    drug = "phenytoin", parameter = "cl1", value = 30, scale = "cv_percent",
    printed_as = "", source = "s", pmid = 1, verification = "read_full_text",
    notes = "", stringsAsFactors = FALSE))
  expect_match(targetAttainmentProblem("phenytoin", X), "saturable")
  expect_null(targetAttainment(
    data.frame(Drug = "phenytoin", Time = 0, Dose = 1000, Units = "mg"),
    noEvents, 70, 170, 35, "male", 480, "phenytoin", target = 10, n = 2))
})

test_that("bad arguments are refused", {
  d <- cefazolinDose(0)
  expect_error(targetAttainment(d, noEvents, 70, 170, 35, "male", 480,
                                "cefazolin", target = 0, n = 2), "positive finite target")
  expect_error(targetAttainment(d, noEvents, 70, 170, 35, "male", 480,
                                "cefazolin", target = c(1, 2), n = 2), "positive finite target")
  expect_error(targetAttainment(d, noEvents, 70, 170, 35, "male", 480,
                                "vancomycin", target = 1, n = 2), "not in the dose table")
})

test_that("the probability matches an independent two-compartment solution", {
  # The engine's concentrations, for 30 different sampled parameter sets at
  # once, against the analytical biexponential bolus response.  The PK set is
  # the model's (this verifies the engine's solution of it, not the covariate
  # model), and the sampling scheme is replicated here so that a change to
  # either shows up as a failure.
  times <- seq(0, 420, by = 20)
  dose <- cefazolinDose(c(0, 240))
  n <- 30L
  pta <- targetAttainment(dose, noEvents, 70, 170, 35, "male", 480, "cefazolin",
                          target = 2, times = times, n = n)
  expect_s3_class(pta, "data.frame")

  omega <- pkVariabilityOmega("cefazolin")
  set.seed(TARGET_ATTAINMENT_SEED)
  eta <- matrix(stats::rnorm(n * length(omega), 0, 1), nrow = n,
                dimnames = list(NULL, names(omega)))
  eta <- sweep(eta, 2, omega, "*")

  X <- getDrugPK("cefazolin", 70, 170, 35, "male", getDrugDefaults("cefazolin"))
  base <- X$PK[["default"]]
  biexponential <- function(mult, t) {
    v1 <- base$v1 * mult[["v1"]]; v2 <- base$v2 * mult[["v2"]]
    cl1 <- base$cl1 * mult[["cl1"]]; cl2 <- base$cl2 * mult[["cl2"]]
    k10 <- cl1 / v1; k12 <- cl2 / v1; k21 <- cl2 / v2
    s <- k10 + k12 + k21; p <- k10 * k21
    a <- (s + sqrt(s^2 - 4 * p)) / 2; b <- (s - sqrt(s^2 - 4 * p)) / 2
    # both amplitudes over (a - b), so that the unit response is 1/v1 at t = 0
    unit <- function(tt) ifelse(tt < 0, 0,
      ((a - k21) / (a - b) * exp(-a * tt) + (k21 - b) / (a - b) * exp(-b * tt)) / v1)
    2000 * (unit(t) + unit(t - 240))
  }
  conc <- vapply(seq_len(n), function(i)
    biexponential(exp(eta[i, ]), times), numeric(length(times)))

  expect_equal(pta$probability, rowMeans(conc >= 2), tolerance = 1e-10)
  expect_equal(pta$p50, apply(conc, 1, stats::median), tolerance = 1e-8)
  expect_equal(pta$p05, apply(conc, 1, stats::quantile, probs = 0.05, names = FALSE),
               tolerance = 1e-8)
})

test_that("the population curve is recovered when the variability is zero", {
  # with omega at essentially nothing every sample is the population patient,
  # so the probability is a step function of the population concentration
  times <- seq(0, 300, by = 30)
  testthat::local_mocked_bindings(pkVariabilityTable = function() data.frame(
    drug = "cefazolin", parameter = "cl1", value = 1e-8, scale = "omega_sd",
    printed_as = "", source = "s", pmid = 1, verification = "read_full_text",
    notes = "", stringsAsFactors = FALSE))
  pta <- targetAttainment(cefazolinDose(0), noEvents, 70, 170, 35, "male", 480,
                          "cefazolin", target = 2, times = times, n = 3)
  # read at the same output times, not interpolated off the native grid: the
  # curve is a sum of exponentials, so linear interpolation of the plot's own
  # grid differs from it in the third figure
  population <- withOutputTimes(times, simulateDrugsWithCovariates(
    cefazolinDose(0), noEvents, 70, 170, 35, "male", 480, FALSE))
  wide <- population[["cefazolin"]]$wide
  expected <- wide$Plasma[match(times, wide$Time)]
  expect_equal(pta$p50, expected, tolerance = 1e-6)
  expect_true(all(pta$probability %in% c(0, 1)))
})

test_that("the shortfall is the first fall below the probability after it is reached", {
  pta <- data.frame(Time = c(0, 10, 20, 30, 40),
                    probability = c(0.2, 1, 1, 0.9, 1))
  # the rise to the first peak is not a shortfall: every regimen starts below
  # its target before any drug has been given
  expect_equal(targetAttainmentShortfall(pta), 30)
  expect_true(is.na(targetAttainmentShortfall(
    data.frame(Time = c(0, 10), probability = c(1, 1)))))
  # a regimen that never attains the target at all is short from the start
  expect_equal(targetAttainmentShortfall(
    data.frame(Time = c(0, 10), probability = c(0.1, 0.2))), 0)
  expect_true(is.na(targetAttainmentShortfall(NULL)))
  # the level is the one asked for
  expect_equal(targetAttainmentShortfall(pta, 0.95), 30)
  expect_true(is.na(targetAttainmentShortfall(pta, 0.5)))
})

test_that("Komatsu's own finding is reproduced: 4 hours fails at high clearance", {
  # The source paper's Monte Carlo (its Fig 4 and Discussion) concluded, for
  # 1 g doses, that "in the case of the 4 h dosing regimen, the MIC of 1.0 was
  # below 90% in patients with good renal function (CLcr >100 mL/min)", and
  # recommended a 3 h interval for CLcr >= 50.  This runs the same comparison
  # through stanpumpR's own engine and its own sampling: the troughs at 3 and
  # 4 h, against 1 mg/L, after 1 g.
  dose <- cefazolinDose(0, mg = 1000)
  troughs <- function(creatinine, weight, age) {
    pta <- targetAttainment(dose, noEvents, weight, 170, age, "male", 300,
                            "cefazolin", target = 1, times = c(180, 240),
                            n = 120, creatinine = creatinine)
    stats::setNames(pta$probability, c("3h", "4h"))
  }
  # A patient just inside the paper's range: Fig 4 runs to CLcr 120, and
  # "good renal function" there is above 100.
  expect_gt(creatinineClearanceCG(70, 40, "male", 0.9), 100)
  expect_lt(creatinineClearanceCG(70, 40, "male", 0.9), 120)
  good <- troughs(creatinine = 0.9, weight = 70, age = 40)
  expect_lt(good[["4h"]], 0.90)   # the paper's finding
  expect_gt(good[["3h"]], 0.90)   # and its recommendation
  expect_gt(good[["3h"]], good[["4h"]])

  # Beyond the paper's range the 3 h interval fails too, which is the clinical
  # point of computing this per patient rather than reading an interval off a
  # guideline: a 25-year-old with a creatinine of 0.7 has a Cockcroft-Gault
  # clearance of about 160 mL/min, a third again beyond Fig 4's widest.
  expect_gt(creatinineClearanceCG(70, 25, "male", 0.7), 120)
  faster <- troughs(creatinine = 0.7, weight = 70, age = 25)
  expect_lt(faster[["3h"]], 0.90)
  expect_lt(faster[["3h"]], good[["3h"]])
})

test_that("a slower patient attains the target for longer", {
  # the direction that makes the prompt worth having: the shortfall arrives
  # earlier in a patient who clears the drug faster
  times <- seq(0, 480, by = 15)
  short <- function(creatinine)
    targetAttainmentShortfall(targetAttainment(
      cefazolinDose(0), noEvents, 70, 170, 35, "male", 480, "cefazolin",
      target = 2, times = times, n = 60, creatinine = creatinine))
  expect_gt(short(2.0), short(0.7))
})

test_that("the caller's random stream is put back", {
  # the seed is fixed so that two redraws agree, but an exported function must
  # not leave the session reseeded: every later sample() in a caller's script
  # would then reproduce this one's
  set.seed(99)
  before <- stats::runif(1)
  set.seed(99)
  invisible(targetAttainment(cefazolinDose(0), noEvents, 70, 170, 35, "male", 240,
                             "cefazolin", target = 2, times = c(0, 120), n = 2))
  expect_equal(stats::runif(1), before)
  # and the answer itself does not move between two identical calls
  args <- list(cefazolinDose(0), noEvents, 70, 170, 35, "male", 240, "cefazolin",
               target = 2, times = c(0, 60, 120), n = 5)
  expect_equal(do.call(targetAttainment, args)$probability,
               do.call(targetAttainment, args)$probability)
})
