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

test_that("a published covariance is drawn: gentamicin differs from independent", {
  # gentamicin is the one registry drug with a published off-diagonal (Smit's
  # cl1-v1 covariance 0.074).  Removing that row makes the draw independent, so
  # comparing the two isolates the correlation's effect: it moves gentamicin's
  # share materially, and it leaves a diagonal drug (cefazolin) identical, which
  # is the invariant that keeps the other registry drugs from moving.
  times <- seq(0, 1440, by = 30)
  gent <- data.frame(Drug = "gentamicin", Time = 0, Dose = 350, Units = "mg",
                     stringsAsFactors = FALSE)
  tblNoCov <- local({
    tbl <- pkVariabilityTable()
    tbl[tbl$scale != PK_VARIABILITY_COVARIANCE_SCALE, ]
  })
  pta <- function(dose, drug) targetAttainment(
    dose, noEvents, 70, 170, 35, "male", 1440, drug, target = 1,
    times = times, n = 200)
  indep <- function(dose, drug) testthat::with_mocked_bindings(
    pta(dose, drug), pkVariabilityTable = function() tblNoCov)

  g_corr <- pta(gent, "gentamicin")
  g_indep <- indep(gent, "gentamicin")
  # the same seed draws the same standard normals, so any difference is the
  # Cholesky factor of the correlation -- the covariance being used
  expect_gt(max(abs(g_corr$probability - g_indep$probability)), 0.03)
  expect_false(isTRUE(all.equal(g_corr$p50, g_indep$p50)))

  # a drug with no off-diagonal is untouched by removing covariance rows: the
  # correlated draw reduces to the independent one, bit for bit
  cef <- cefazolinDose(c(0, 240))
  c_corr <- pta(cef, "cefazolin")
  c_indep <- indep(cef, "cefazolin")
  expect_identical(c_corr$probability, c_indep$probability)
  expect_identical(c_corr$p50, c_indep$p50)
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

test_that("each dose's own time and the instant before it are among the times read", {
  # A dose's own time is read after the dose, so the share a redose ends is at
  # no time an even grid holds: the times read are the even steps, each dose's
  # own time and the instant before it.
  before <- TARGET_ATTAINMENT_BEFORE_DOSE
  expect_equal(before, PRE_DOSE_OFFSET)   # the engine's own pre-dose point
  times <- targetAttainmentTimes(cefazolinDose(c(0, 192.25)), 480, n = 120)
  even <- seq(0, 480, length.out = 120)
  expect_true(all(even %in% times))
  expect_true(all(c(192.25 - before, 192.25) %in% times))
  # nothing else: 120 even steps, the redose and the instant before it (the
  # dose at 0 is an even step, and nothing is read before the start)
  expect_length(times, 122)
  expect_false(is.unsorted(times, strictly = TRUE))
  expect_true(all(times >= 0 & times <= 480))

  # the rows' own times and the repeats of a scheduled row, inside the run
  doses <- data.frame(Drug = "cefazolin", Time = c(0, 100, 30), Dose = c(1, 1, 1),
                      Units = c("mg tid", "mg", "mg"), stringsAsFactors = FALSE)
  expect_equal(targetAttainmentDoseTimes(doses, 1000), c(0, 30, 100, 480, 960))
  expect_equal(targetAttainmentDoseTimes(doses, 400), c(0, 30, 100))
  # a repeat at the end of the run is given, as the simulation gives it
  expect_equal(targetAttainmentDoseTimes(doses, 480), c(0, 30, 100, 480))
  # a schedule stopped by a 0 in its own unit repeats no further
  stopped <- rbind(doses, data.frame(Drug = "cefazolin", Time = 500, Dose = 0,
                                     Units = "mg tid", stringsAsFactors = FALSE))
  expect_equal(targetAttainmentDoseTimes(stopped, 1000), c(0, 30, 100, 480, 500))
  repeats <- targetAttainmentTimes(doses, 1000, n = 5)
  expect_true(all(c(480, 960, 480 - before, 960 - before) %in% repeats))

  # a window that starts after 0 (the plot's Min time): only what is inside it
  window <- targetAttainmentTimes(cefazolinDose(c(0, 100, 240)), 480, minimum = 100, n = 3)
  expect_equal(window, c(100, 240 - before, 240, 290, 480))
  expect_equal(targetAttainmentDoseTimes(cefazolinDose(c(0, 100, 240)), 480, 100), c(100, 240))
  # no dose table, or an empty one, is the even steps alone
  expect_equal(targetAttainmentTimes(NULL, 60, n = 4), c(0, 20, 40, 60))
  expect_equal(targetAttainmentTimes(cefazolinDose(0)[0, ], 60, n = 4), c(0, 20, 40, 60))
  # a time the table cannot give as a number is left out, not an error
  odd <- cefazolinDose(c(0, 50))
  odd$Time <- c("0", "soon")
  expect_equal(targetAttainmentDoseTimes(odd, 60), 0)
})

test_that("the default times hold the share a redose ends, not only what it restores", {
  # With no `times` given the table holds the instant before the redose (read
  # before it) and the redose's own time (read after it), so
  # targetAttainmentShortfall() can see a fall that the redose ends.
  dose <- cefazolinDose(c(0, 192.25))
  pta <- targetAttainment(dose, noEvents, 70, 170, 40, "male", 480, "cefazolin",
                          target = 2, n = 3, creatinine = 0.9)
  at <- function(t) pta[match(t, pta$Time), ]
  pre <- at(192.25 - TARGET_ATTAINMENT_BEFORE_DOSE)
  post <- at(192.25)
  expect_false(anyNA(c(pre$Time, post$Time)))
  expect_equal(nrow(pta), TARGET_ATTAINMENT_TIMES + 2L)
  # the redose is 2000 mg into every sampled patient's central volume: the
  # lowest of them after it is above the highest of them before it
  expect_gt(post$p05, pre$p95)
  # and the instant before it is what one dose alone gives at that instant
  alone <- targetAttainment(cefazolinDose(0), noEvents, 70, 170, 40, "male", 480,
                            "cefazolin", target = 2, n = 3, creatinine = 0.9,
                            times = pre$Time)
  expect_equal(pre$p50, alone$p50, tolerance = 1e-10)
  expect_equal(pre$probability, alone$probability)
  # only this drug's doses are read for it, whatever else the table holds
  both <- rbind(dose, data.frame(Drug = "propofol", Time = 77, Dose = 100, Units = "mg",
                                 stringsAsFactors = FALSE))
  expect_equal(targetAttainment(both, noEvents, 70, 170, 40, "male", 480, "cefazolin",
                                target = 2, n = 3, creatinine = 0.9)$Time, pta$Time)
  # times of the caller's own are read as given, and no others
  expect_equal(targetAttainment(dose, noEvents, 70, 170, 40, "male", 480, "cefazolin",
                                target = 2, n = 3, times = c(0, 100, 200))$Time,
               c(0, 100, 200))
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

# ── The panel and the redose prompt ──────────────────────────────────────

test_that("the panel's series name maps back to its drug exactly", {
  expect_equal(targetAttainmentName("cefazolin"), "cefazolin target attainment")
  # matched against the drugs given, so a drug is not read out of a name that
  # merely ends in the panel's words
  expect_equal(targetAttainmentSeriesDrug("cefazolin target attainment", "cefazolin"),
               "cefazolin")
  expect_true(is.na(targetAttainmentSeriesDrug("cefazolin", "cefazolin")))
  expect_true(is.na(targetAttainmentSeriesDrug("vancomycin target attainment", "cefazolin")))
  # and nothing is read out when no drug is given
  expect_true(all(is.na(targetAttainmentSeriesDrug("cefazolin target attainment",
                                                   character(0)))))
})

test_that("the control is relevant only for a drug whose variability was read", {
  expect_equal(targetAttainmentCandidates(c("cefazolin", "propofol")), "cefazolin")
  expect_length(targetAttainmentCandidates(c("propofol", "fentanyl")), 0)
  expect_length(targetAttainmentCandidates(character(0)), 0)
  # the Graph Option follows it
  expect_true(relevantFields("cefazolin", plotted = "cefazolin")[["showTargetAttainment"]])
  expect_false(relevantFields("propofol", plotted = "propofol")[["showTargetAttainment"]])
  # a drug in the table but not drawn does not bring the control
  expect_false(relevantFields("cefazolin", plotted = character(0))[["showTargetAttainment"]])
})

test_that("a drug individualized from measured levels is refused", {
  # the posterior is narrower than omega, so sampling the published
  # between-patient variability about it would overstate the spread; the
  # credible band of an individualized drug is step 5 of the review
  X <- getDrugPK("cefazolin", 70, 170, 35, "male", getDrugDefaults("cefazolin"))
  expect_null(targetAttainmentProblem("cefazolin", X))
  Xi <- getDrugPK("cefazolin", 70, 170, 35, "male", getDrugDefaults("cefazolin"),
                  individual = list(clearance = 1.3, volume = 0.9))
  expect_match(targetAttainmentProblem("cefazolin", Xi), "individualized")
})

test_that("a drug with no threshold has nothing to be above", {
  X <- getDrugPK("cefazolin", 70, 170, 35, "male", getDrugDefaults("cefazolin"))
  expect_equal(targetAttainmentTarget(X), 2)
  X$endCe <- 0
  expect_null(targetAttainmentTarget(X))
  expect_match(targetAttainmentProblem("cefazolin", X), "no threshold")
})

test_that("the crossing time is rounded down, never up", {
  # the crossing is a Monte-Carlo estimate and much noisier than the
  # probability, so the prompt must not name a time at which the share is
  # still being held
  expect_equal(targetAttainmentRoundedTime(193.4), 190)
  expect_equal(targetAttainmentRoundedTime(195), 195)
  expect_equal(targetAttainmentRoundedTime(2), 0)
  expect_true(is.na(targetAttainmentRoundedTime(NA_real_)))
  expect_true(is.na(targetAttainmentRoundedTime(NA)))
})

test_that("the prompt says the share, the threshold and what it leaves out", {
  m <- targetAttainmentMessage("cefazolin", "3.2 hours", 2, "mcg/ml")
  expect_match(m, "Redose cefazolin")
  expect_match(m, "by 3.2 hours")
  expect_match(m, "95%")
  expect_match(m, "2 mcg/ml")
  # it admits what it leaves out, because almost no source publishes a
  # between-occasion variability and the share is therefore optimistic
  expect_match(m, "between-occasion")
  expect_match(m, "optimistic")
  # at time 0 it does not say "by 0"
  expect_match(targetAttainmentMessage("cefazolin", NULL, 2, "mcg/ml"), "from the start")
})

test_that("the `simulate` hook gives the same answer as the default path", {
  # the app passes its own `simulate` so that the panel is computed from the
  # PK the plot draws; a hook that does what the default does must give the
  # identical answer, or the app's panel and a script's number would differ
  times <- c(0, 60, 120, 180, 240)
  args <- list(dose = cefazolinDose(0), events = noEvents, weight = 70,
               height = 170, age = 35, sex = "male", maximum = 240,
               drug = "cefazolin", target = 2, times = times, n = 8,
               creatinine = 0.9)
  plain <- do.call(targetAttainment, args)
  mine <- function(multipliers) {
    s <- withOutputTimes(times, simulateDrugsWithCovariates(
      dose = args$dose, events = args$events, weight = 70, height = 170,
      age = 35, sex = "male", maximum = 240, plotRecovery = FALSE,
      creatinine = 0.9, pkMultipliers = list(cefazolin = multipliers)))
    s[["cefazolin"]]$wide$Plasma[match(times, s[["cefazolin"]]$wide$Time)]
  }
  hooked <- do.call(targetAttainment, c(args, list(simulate = mine)))
  expect_equal(hooked$probability, plain$probability)
  expect_equal(hooked$p50, plain$p50)
  # and the hook's caller need not have the drug in a dose table of its own:
  # it has already built the drug itself
  expect_equal(do.call(targetAttainment,
                       c(args[setdiff(names(args), "dose")],
                         list(dose = cefazolinDose(0, mg = 0), simulate = mine)))$probability,
               plain$probability)
})

test_that("the panel is drawn under its drug, banded at the share held to", {
  times <- seq(0, 480, by = 20)
  pta <- targetAttainment(cefazolinDose(c(0, 240)), noEvents, 70, 170, 35, "male",
                          480, "cefazolin", target = 2, times = times, n = 20,
                          creatinine = 0.9)
  sims <- simulateDrugsWithCovariates(
    dose = cefazolinDose(c(0, 240)), events = noEvents, weight = 70, height = 170,
    age = 35, sex = "male", maximum = 480, plotRecovery = FALSE, creatinine = 0.9)
  plotOne <- function(normalization = NORMALIZE_NONE, typical = "Range")
    simulationPlot(drugs = sims, events = noEvents,
                   drugDefaults = getDrugDefaults("cefazolin"),
                   eventDefaults = getEventDefaults(),
                   xBreaks = seq(0, 480, 60), xLabels = seq(0, 480, 60),
                   xMinimum = 0, xMaximum = 480, typical = typical,
                   normalization = normalization,
                   targetAttainment = list(cefazolin = pta))
  p <- plotOne()
  wraps <- unique(as.character(p$plotResults$Wrap))
  panel <- grep("target attainment", wraps, value = TRUE)
  expect_length(panel, 1)
  expect_match(panel, TARGET_ATTAINMENT_UNITS, fixed = TRUE)
  # directly under the drug's own panel
  expect_equal(which(wraps == panel), which(grepl("^cefazolin\n", wraps)) + 1)
  # the series is the probability in per cent
  rows <- p$plotResults[as.character(p$plotResults$Wrap) == panel, ]
  expect_equal(rows$Y, 100 * pta$probability[pta$Time %in% rows$Time])
  expect_true(all(rows$Y >= 0 & rows$Y <= 100))
  # the band is the share held to, up to 100%, in both band modes: a stated
  # range, not 5% about a typical value
  bandOf <- function(plot) {
    for (layer in plot$plotObject$layers) {
      d <- layer$data
      if (!is.data.frame(d) || !"ymin" %in% names(d) || !"Wrap" %in% names(d)) next
      hit <- d[as.character(d$Wrap) == panel, , drop = FALSE]
      if (nrow(hit) > 0) return(unlist(hit[1, c("ymin", "ymax")]))
    }
    NULL
  }
  expect_equal(unname(bandOf(p)), TARGET_ATTAINMENT_BAND)
  expect_equal(unname(bandOf(plotOne(typical = "Mid"))), TARGET_ATTAINMENT_BAND)
  # the panel is anchored 0 to 100, so the band is not stretched to the
  # probabilities reached
  blank <- NULL
  for (layer in p$plotObject$layers) {
    d <- layer$data
    if (is.data.frame(d) && identical(names(d), c("Wrap", "Y")))
      blank <- d[as.character(d$Wrap) == panel, ]
  }
  expect_true(100 %in% blank$Y)
  # and nothing is drawn under normalization
  for (n in setdiff(PLOT_NORMALIZATIONS, NORMALIZE_NONE))
    expect_false(any(grepl("target attainment",
                           as.character(plotOne(normalization = n)$plotResults$Wrap))))
})

test_that("a teaching scenario never loads the panel on", {
  # it costs a simulation per sampled patient, so a scenario about something
  # else must not make its page take half a minute to draw
  expect_false(helpScenarioDefaultOptions()$showTargetAttainment)
})
