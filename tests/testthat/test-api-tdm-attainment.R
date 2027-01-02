# POST /tdm/v1/attainment, the probability of target attainment over HTTP
# (apiTdmAttainment() in R/api-engines.R).  In process, on hand-built Rook
# requests (rookRequest(), helpers.R): no network.  A file of its own, so
# that it does not meet another branch's additions to test-api-engines.R.
#
# Most requests ask for 100 samples, the fewest the endpoint takes: a sample
# is about 0.015 s, and the tests are of the endpoint, not of the sampling,
# which test-target-attainment.R holds to an independent solution.

attainmentPatient <- list(weight = 70, height = 170, age = 40, sex = "male", creatinine = 0.9)
# each argument takes the place of the request's field (NULL removes it)
attainmentRequest <- function(...)
{
  request <- list(
    patient = attainmentPatient, duration = 8, timeUnit = "hours",
    output = list(interval = 1), samples = 100,
    doses = list(list(Drug = "cefazolin", Time = 0, Dose = 2000, Units = "mg"),
                 list(Drug = "cefazolin", Time = 4, Dose = 2000, Units = "mg")))
  given <- list(...)
  for (k in names(given)) request[k] <- list(given[[k]])
  request[!vapply(request, is.null, logical(1))]
}
# as a client's JSON arrives
attainmentParsed <- function(x)
  apiParseRequest(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA)))
attainment <- function(...) suppressMessages(apiTdmAttainment(attainmentParsed(attainmentRequest(...))))
# the request as it stands, run once for the tests that only read its answer
attainmentBaseline <- local({
  kept <- NULL
  function() {
    if (is.null(kept)) kept <<- attainment()
    kept
  }
})
attainmentRefused <- function(request, pattern, status = 400L)
{
  e <- tryCatch(suppressMessages(apiTdmAttainment(attainmentParsed(request))), error = function(e) e)
  expect_s3_class(e, "stanpumpr_api_error")
  expect_match(conditionMessage(e), pattern)
  expect_equal(e$status, status)
  invisible(e)
}
noEvents <- data.frame(Time = numeric(0), Event = character(0))
cefazolinDoses <- data.frame(Drug = "cefazolin", Time = c(0, 240), Dose = 2000, Units = "mg",
                             stringsAsFactors = FALSE)

test_that("the attainment API returns what targetAttainment() returns", {
  out <- attainmentBaseline()
  # the R function, asked directly, on the grid the crossing is looked for on
  grid <- seq(0, 480, by = 5)
  direct <- suppressMessages(targetAttainment(
    cefazolinDoses, noEvents, 70, 170, 40, "male", 480, "cefazolin", target = 2,
    times = grid, n = 100, creatinine = 0.9))
  expect_equal(out$timeseries$Time, seq(0, 480, by = 60))
  at <- match(out$timeseries$Time, direct$Time)
  expect_equal(out$timeseries$Probability, direct$probability[at], tolerance = 1e-12)
  expect_equal(out$timeseries$P05, direct$p05[at], tolerance = 1e-8)
  expect_equal(out$timeseries$P50, direct$p50[at], tolerance = 1e-8)
  expect_equal(out$timeseries$P95, direct$p95[at], tolerance = 1e-8)
  # the crossing is the app's own: the shortfall, rounded down
  expect_equal(out$crossing$status, "falls")
  expect_equal(out$crossing$time, targetAttainmentRoundedTime(targetAttainmentShortfall(direct)))
  # the target is the drug's own threshold where the request gives none, and
  # the variability is the registry's, as the R function sampled it
  expect_equal(out$target$value, 2)
  expect_equal(out$target$basis, "threshold")
  expect_equal(out$target$units, "mcg/mL")
  expect_equal(out$drug$ConcentrationUnits, "mcg/mL")
  omega <- pkVariabilityOmega("cefazolin")
  expect_equal(out$variability$Parameter, toupper(names(omega)))
  expect_equal(out$variability$LogSD, as.numeric(omega))
  # Komatsu 2024's printed per cent CVs come back as printed
  expect_equal(out$variability$CV, c(25.6, 44.2, 45.2, 20.9), tolerance = 1e-8)
  expect_true(all(out$variability$PMID == 38771029))
  # a second identical request is the same answer: the seed is fixed
  again <- attainment()
  expect_identical(again$timeseries, out$timeseries)
  expect_identical(again$crossing, out$crossing)
})

test_that("a drug drawn with a published covariance says so, and is the R function's answer", {
  # Gentamicin's clearance and central volume are drawn together, with Smit
  # 2020's covariance (pkVariabilityOmegaMatrix()).  The response has to say
  # so: "sampled on its own" would be untrue of this drug.
  doses <- data.frame(Drug = "gentamicin", Time = 0, Dose = 350, Units = "mg", stringsAsFactors = FALSE)
  out <- attainment(doses = list(list(Drug = "gentamicin", Time = 0, Dose = 350, Units = "mg")),
                    duration = 24, output = list(interval = 4), target = 1)
  Omega <- pkVariabilityOmegaMatrix("gentamicin")
  expect_gt(abs(Omega["cl1", "v1"]), 0)
  expect_equal(out$attainment$parameterCorrelation, "as published")
  expect_equal(nrow(out$correlations), 1)
  expect_equal(out$correlations$Parameters, "CL1:V1")
  expect_equal(out$correlations$Covariance, Omega["cl1", "v1"])
  expect_equal(out$correlations$Correlation,
               Omega["cl1", "v1"] / sqrt(Omega["cl1", "cl1"] * Omega["v1", "v1"]))
  expect_equal(out$correlations$Correlation, 0.67, tolerance = 0.01)
  expect_equal(out$correlations$PMID, 32785707)
  expect_match(out$correlations$Source, "Smit 2020", fixed = TRUE)
  expect_match(out$caveats[3],
               "Sampled with the covariance this drug's source prints between CL1 and V1 (correlation 0.67).",
               fixed = TRUE)
  # both of its sampled parameters are in the pair, so nothing is on its own
  expect_no_match(out$caveats[3], "on its own", fixed = TRUE)
  expect_no_match(out$caveats[3], "optimistic", fixed = TRUE)
  # the other three statements are the same for every drug
  expect_identical(out$caveats[c(1, 2, 4)], attainmentBaseline()$caveats[c(1, 2, 4)])
  # and the numbers are the correlated draw's, as the R function gives them
  direct <- suppressMessages(targetAttainment(
    doses, noEvents, 70, 170, 40, "male", 1440, "gentamicin", target = 1,
    times = out$timeseries$Time, n = 100, creatinine = 0.9))
  expect_equal(out$timeseries$Probability, direct$probability, tolerance = 1e-12)
  expect_equal(out$timeseries$P50, direct$p50, tolerance = 1e-8)
  expect_true(any(out$timeseries$Probability > 0 & out$timeseries$Probability < 1))
})

test_that("the sentence on sampling follows the pairs drawn together", {
  one <- data.frame(Parameters = "CL1:V1", Correlation = 0.5, stringsAsFactors = FALSE)
  # two parameters, one pair: all of them
  expect_equal(apiAttainmentSampling(one, 2),
               "Sampled with the covariance this drug's source prints between CL1 and V1 (correlation 0.50).")
  # four parameters, one pair: the others are still on their own, and said so
  mixed <- apiAttainmentSampling(one, 4)
  expect_match(mixed, "between CL1 and V1 (correlation 0.50).", fixed = TRUE)
  expect_match(mixed, "Every other pair of parameters is sampled on its own.", fixed = TRUE)
  expect_match(mixed, "up or down by its sign", fixed = TRUE)
  two <- rbind(one, data.frame(Parameters = "CL2:V2", Correlation = -0.25, stringsAsFactors = FALSE))
  expect_match(apiAttainmentSampling(two, 4),
               "between CL1 and V1 (correlation 0.50), CL2 and V2 (correlation -0.25).", fixed = TRUE)
  # none: by an empty table or by none at all
  expect_match(apiAttainmentSampling(one[0, ], 2), "Each parameter is sampled on its own", fixed = TRUE)
  expect_match(apiAttainmentSampling(NULL, 2), "Each parameter is sampled on its own", fixed = TRUE)

  # the pairs are read off the matrix the samples were drawn from
  Omega <- matrix(c(0.04, 0.012, 0, 0.012, 0.09, 0, 0, 0, 0.01), 3,
                  dimnames = list(c("cl1", "v1", "cl2"), c("cl1", "v1", "cl2")))
  got <- apiAttainmentCorrelations("gentamicin", Omega)
  expect_equal(got$Parameters, "CL1:V1")
  expect_equal(got$Correlation, 0.012 / sqrt(0.04 * 0.09))
  expect_equal(got$Covariance, 0.012)
  expect_equal(got$PMID, 32785707)
  # a diagonal matrix, one parameter, or a result that carries no matrix: none
  expect_equal(nrow(apiAttainmentCorrelations("cefazolin", diag(c(0.04, 0.09)))), 0)
  expect_equal(nrow(apiAttainmentCorrelations("cefazolin", matrix(0.04, 1, 1))), 0)
  expect_equal(nrow(apiAttainmentCorrelations("cefazolin", NULL)), 0)
  # a pair the record has no row for is still listed, without a source
  lone <- apiAttainmentCorrelations("cefazolin", Omega)
  expect_equal(lone$Parameters, "CL1:V1")
  expect_true(is.na(lone$Source))
  # the record may name a pair in either order (pkVariabilityOmegaMatrix()
  # fills both halves), and its source is found either way
  testthat::local_mocked_bindings(pkVariabilityTable = function() data.frame(
    drug = "adrug", parameter = "v1:cl1", scale = PK_VARIABILITY_COVARIANCE_SCALE,
    source = "A source", pmid = 1L, stringsAsFactors = FALSE))
  turned <- apiAttainmentCorrelations("adrug", Omega)
  expect_equal(turned$Parameters, "CL1:V1")
  expect_equal(turned$Source, "A source")
  expect_equal(turned$PMID, 1L)
})

test_that("the defaults are the app's: its samples, its seed, its 95%", {
  asked <- NULL
  testthat::local_mocked_bindings(targetAttainment = function(..., n, seed) {
    asked <<- list(n = n, seed = seed)
    stop("stopped by the test")
  })
  e <- attainmentRefused(attainmentRequest(samples = NULL), "stopped by the test", 422L)
  expect_equal(asked$n, TARGET_ATTAINMENT_SAMPLES)
  expect_equal(asked$seed, TARGET_ATTAINMENT_SEED)
  attainmentRefused(attainmentRequest(samples = 250, seed = 7), "stopped by the test", 422L)
  expect_equal(asked, list(n = 250L, seed = 7L))
})

test_that("every response says what the number is and is not", {
  out <- attainmentBaseline()
  # a priori: no measured concentration
  expect_equal(out$attainment$basis, "a priori")
  expect_equal(out$attainment$measuredConcentrations, "not used")
  # a little optimistic: no between-occasion variability
  expect_equal(out$attainment$betweenOccasionVariability, "not included")
  expect_equal(out$attainment$bias, "optimistic")
  # each parameter sampled on its own, which is not part of that optimism:
  # its direction is not known.  Cefazolin's record holds no covariance.
  expect_equal(out$attainment$parameterCorrelation, "not included")
  expect_equal(nrow(out$correlations), 0)
  expect_named(out$correlations, c("Parameters", "Correlation", "Covariance", "Source", "PMID"))
  # the residual is a measurement's error, and is not in it either
  expect_equal(out$attainment$residualError, "not included")
  # the crossing is rounded down to 5 minutes, never to the minute
  expect_equal(out$crossing$roundedDownTo, TARGET_ATTAINMENT_ROUNDING)
  expect_equal(out$crossing$time %% 5, 0)
  expect_equal(out$crossing$earliest %% 5, 0)
  expect_equal(out$crossing$latest %% 5, 0)
  expect_length(out$caveats, 4)
  expect_match(out$caveats[1], "A priori", fixed = TRUE)
  expect_match(out$caveats[1], "No measured concentration", fixed = TRUE)
  expect_match(out$caveats[2], "optimistic", fixed = TRUE)
  expect_match(out$caveats[2], "between-occasion", fixed = TRUE)
  # the independence is not called optimistic, its direction being unrecorded
  expect_no_match(out$caveats[2], "sampled on its own", fixed = TRUE)
  expect_match(out$caveats[3], "sampled on its own", fixed = TRUE)
  # said of this drug's record, never of what sources print or of every drug:
  # gentamicin's source prints a covariance, and it is used
  expect_match(out$caveats[3], "the record of this drug's published variability holds no covariance",
               fixed = TRUE)
  expect_no_match(out$caveats[3], "sources print the variability of each and no", fixed = TRUE)
  expect_no_match(out$caveats[3], "even where a source prints one", fixed = TRUE)
  expect_match(out$caveats[3], "up or down by its sign", fixed = TRUE)
  expect_no_match(out$caveats[3], "optimistic", fixed = TRUE)
  expect_match(out$caveats[4], "rounded down to 5 minutes", fixed = TRUE)
  expect_match(out$caveats[4], "must not be reported to the minute", fixed = TRUE)
  # and the JSON carries them
  json <- apiEngineJson(out)
  expect_match(json, '"basis":"a priori"', fixed = TRUE)
  expect_match(json, '"caveats":["A priori', fixed = TRUE)
})

test_that("the Monte-Carlo error is stated with the number of samples", {
  out <- attainmentBaseline()
  expect_equal(out$attainment$samples, 100L)
  expect_equal(out$attainment$standardError, sqrt(0.95 * 0.05 / 100))
  expect_equal(out$attainment$intervalLevel, 0.95)
  s <- out$timeseries
  expect_true(all(s$ProbabilityLow <= s$Probability & s$Probability <= s$ProbabilityHigh))
  # Wilson's score interval, against R's own (prop.test without the
  # continuity correction), at a share of 1, of 0 and between
  for (n in c(100, 400)) for (x in c(0, 1, 37, n - 5, n)) {
    ours <- apiAttainmentInterval(x / n, n)
    theirs <- suppressWarnings(stats::prop.test(x, n, correct = FALSE)$conf.int)
    expect_equal(c(ours$lower, ours$upper), as.numeric(theirs), tolerance = 1e-9,
                 info = paste(x, "of", n))
  }
  # with every sample above the target, 100 samples can just show 95% and
  # 50 could not: why the endpoint takes no fewer than 100
  expect_gt(apiAttainmentInterval(1, 100)$lower, 0.95)
  expect_lt(apiAttainmentInterval(1, 50)$lower, 0.95)
  expect_equal(TDM_ATTAINMENT_MIN_SAMPLES, 100L)
  # more samples, a narrower interval and the same answer within it
  more <- attainment(samples = 400)
  expect_equal(more$attainment$standardError, sqrt(0.95 * 0.05 / 400))
  width <- function(x) mean(x$timeseries$ProbabilityHigh - x$timeseries$ProbabilityLow)
  expect_lt(width(more), width(out))
  expect_true(all(more$timeseries$Probability >= s$ProbabilityLow - 0.05 &
                  more$timeseries$Probability <= s$ProbabilityHigh + 0.05))
  expect_lte(more$crossing$latest - more$crossing$earliest,
             out$crossing$latest - out$crossing$earliest)
})

test_that("the crossing, and the times between which the samples cannot place it", {
  pta <- function(p) data.frame(Time = seq(0, by = 5, length.out = length(p)), probability = p)
  # never at the probability
  never <- apiAttainmentCrossing(pta(c(0, 0.5, 0.9, 0.94, 0.9)), 0.95, 400)
  expect_equal(never$status, "never reached")
  expect_null(never$time)
  # reached and held to the end
  held <- apiAttainmentCrossing(pta(c(0, 1, 1, 0.99, 0.96)), 0.95, 400)
  expect_equal(held$status, "held")
  expect_null(held$time); expect_null(held$earliest); expect_null(held$latest)
  # Falls.  At 400 samples the 95% interval of a share of 0.99 lies above
  # 0.95 and that of 0.90 below it; those of 0.97, 0.96 and 0.94 hold it.
  falls <- apiAttainmentCrossing(pta(c(0, 1, 1, 1, 0.99, 0.97, 0.96, 0.94, 0.90, 0.80)), 0.95, 400)
  expect_equal(falls$status, "falls")
  expect_equal(falls$time, 35)       # the first share below 0.95
  expect_equal(falls$earliest, 25)   # 0.97: the first the samples cannot tell from 0.95
  expect_equal(falls$latest, 35)     # 0.94: the last; 0.90 is below it for certain
  # From 100 samples the same shares are less certain, either way: 0.99 is
  # one patient below the target, and 0.91 cannot be told from 0.95 (from
  # 400 it can: the last time is then the one before)
  shares <- c(0, 1, 1, 1, 0.99, 0.97, 0.96, 0.94, 0.91, 0.80)
  wide <- apiAttainmentCrossing(pta(shares), 0.95, 100)
  expect_equal(c(wide$time, wide$earliest, wide$latest), c(35, 20, 40))
  narrow <- apiAttainmentCrossing(pta(shares), 0.95, 400)
  expect_equal(c(narrow$time, narrow$earliest, narrow$latest), c(35, 25, 35))
  # an abrupt fall is placed exactly
  sharp <- apiAttainmentCrossing(pta(c(0, 1, 1, 0.5, 0.2)), 0.95, 400)
  expect_equal(c(sharp$time, sharp$earliest, sharp$latest), c(15, 15, 15))
  # the run starts no earlier than the share first reached the probability
  rise <- apiAttainmentCrossing(pta(c(0, 0.94, 0.96, 0.96, 0.94, 0.5)), 0.95, 400)
  expect_equal(c(rise$time, rise$earliest, rise$latest), c(20, 10, 20))
  # a time between two marks is rounded down, and its end up
  odd <- data.frame(Time = c(0, 3, 8, 13, 18), probability = c(1, 1, 0.96, 0.94, 0.5))
  placed <- apiAttainmentCrossing(odd, 0.95, 400)
  expect_equal(c(placed$time, placed$earliest, placed$latest), c(10, 5, 15))
  # a share that recovers after a redose does not carry the run past a time
  # the samples place below the probability
  redose <- apiAttainmentCrossing(pta(c(1, 1, 0.5, 0.96, 1)), 0.95, 400)
  expect_equal(c(redose$time, redose$earliest, redose$latest), c(10, 10, 10))
})

test_that("the crossing does not move with the times a request reads", {
  hourly <- attainmentBaseline()
  two <- attainment(output = list(times = c(0.123, 2.71)))
  expect_equal(two$timeseries$Time, c(0.123, 2.71) * 60)
  expect_identical(two$crossing, hourly$crossing)
  expect_equal(hourly$crossing$step, 5)
  # a run too long for a mark every 5 minutes is looked at less often, and says so
  long <- attainment(duration = 30, timeUnit = "days", output = list(interval = 5),
                     doses = list(list(Drug = "cefazolin", Time = 0, Dose = 2000, Units = "mg tid")))
  expect_equal(long$crossing$step, 25)
  expect_equal(long$crossing$time %% 5, 0)
})

test_that("a shortfall that a redose ends is not reported as held", {
  # Devin's review of PR 1469.  A dose's own time is read after the dose, so
  # the share just before a redose is at no time a regular grid holds: it was
  # 0.95 at 195 minutes, 0.94 at 199 and 1 at 200, and the crossing was "held".
  asked <- NULL
  share <- function(t) ifelse(t >= 197 & t < 200, 0.9, 1)
  testthat::local_mocked_bindings(targetAttainment = function(..., times, n, seed) {
    asked <<- times
    structure(data.frame(Time = times, probability = share(times), p05 = 1, p50 = 2, p95 = 3),
              target = 2, samples = n, omega = pkVariabilityOmega("cefazolin"))
  })
  redose <- function(at) attainment(
    duration = 300, timeUnit = "minutes", output = list(times = c(0, 195, 200)),
    doses = list(list(Drug = "cefazolin", Time = 0, Dose = 2000, Units = "mg"),
                 list(Drug = "cefazolin", Time = at, Dose = 2000, Units = "mg")))
  out <- redose(200)
  expect_true((200 - TARGET_ATTAINMENT_BEFORE_DOSE) %in% asked)
  expect_true(200 %in% asked)
  expect_equal(out$crossing$status, "falls")
  expect_equal(out$crossing$time, 195)          # rounded down from the instant before the dose
  expect_equal(out$crossing$time %% 5, 0)
  # what is read is still only what was asked for
  expect_equal(out$timeseries$Time, c(0, 195, 200))
  expect_equal(out$timeseries$Probability, c(1, 1, 1))
  # a dose between two marks: the instant before it, and its own time, are looked at too
  share <- function(t) ifelse(t >= 201 & t < 202, 0.9, 1)
  out <- redose(202)
  expect_true(all(c(202 - TARGET_ATTAINMENT_BEFORE_DOSE, 202) %in% asked))
  expect_equal(c(out$crossing$status, out$crossing$time), c("falls", "200"))
  # and before each repeat of a scheduled dose
  share <- function(t) ifelse(t >= 957 & t < 960, 0.9, 1)
  out <- attainment(duration = 1, timeUnit = "days", output = list(interval = 12),
                    doses = list(list(Drug = "cefazolin", Time = 0, Dose = 2000, Units = "mg tid")))
  expect_true(all((c(480, 960) - TARGET_ATTAINMENT_BEFORE_DOSE) %in% asked))
  expect_equal(c(out$crossing$status, out$crossing$time), c("falls", "955"))
  # a dose at the very start has no instant before it, and none is asked for
  expect_false(any(asked < 0))
  # the doses' times and the instant are the app's own, so that the endpoint
  # and the panel read the same instants (test-target-attainment.R holds
  # targetAttainmentDoseTimes() itself)
  doses <- data.frame(Drug = "cefazolin", Time = c(0, 100, 30), Dose = c(1, 1, 1),
                      Units = c("mg tid", "mg", "mg"))
  expect_equal(targetAttainmentDoseTimes(doses, 1000), c(0, 30, 100, 480, 960))
  expect_equal(TARGET_ATTAINMENT_BEFORE_DOSE, PRE_DOSE_OFFSET)
})

test_that("a target, a free-drug MIC, or the drug's own threshold", {
  # cefazolin is plotted unbound, so its MIC is its target
  mic <- attainment(mic = 1)
  target <- attainment(target = 1)
  expect_equal(mic$target$value, 1)
  expect_equal(mic$target$basis, "mic")
  expect_equal(target$target$basis, "target")
  expect_identical(mic$timeseries, target$timeseries)
  # a lower target is held longer
  expect_true(all(target$timeseries$Probability >= attainmentBaseline()$timeseries$Probability))
  # cefepime is plotted as total drug, 80% of it free: an MIC of 8 mg/L free
  # is 10 on its curve, which is its own threshold
  cefepime <- function(...) attainment(doses = list(list(Drug = "cefepime", Time = 0, Dose = 2000, Units = "mg")), ...)
  byMic <- cefepime(mic = 8)
  expect_equal(byMic$target$value, 10)
  expect_equal(byMic$target$value, antibioticPlottedConcentration("cefepime", 8))
  expect_equal(byMic$target$plotted, "total")
  own <- cefepime()
  expect_equal(own$target$value, 10)
  expect_equal(own$target$mic, 8)
  expect_identical(own$timeseries, byMic$timeseries)
  attainmentRefused(attainmentRequest(target = 2, mic = 1), "not both")
  attainmentRefused(attainmentRequest(target = 0), "above 0")
  attainmentRefused(attainmentRequest(mic = -1), "mic")
  attainmentRefused(attainmentRequest(target = TRUE), "not true or false")
})

test_that("an individualized patient is refused, with the reason", {
  for (field in list(list(levels = list(list(Time = 3, Concentration = 30))),
                     list(pkMultipliers = list(cefazolin = list(CL1 = 2))))) {
    e <- attainmentRefused(do.call(attainmentRequest, field), names(field))
    expect_match(conditionMessage(e), "a priori calculation", fixed = TRUE)
    expect_match(conditionMessage(e), "individualized", fixed = TRUE)
    expect_match(conditionMessage(e), "overstate the spread", fixed = TRUE)
    expect_match(conditionMessage(e), "/tdm/v1/fit", fixed = TRUE)
  }
  # nothing given is nothing to refuse
  expect_equal(attainment(levels = list())$crossing$status, "falls")
})

test_that("a drug without a read variability is refused, never given a generic prior", {
  propofol <- list(list(Drug = "propofol", Time = 0, Dose = 100, Units = "mg"))
  e <- attainmentRefused(attainmentRequest(doses = propofol),
                         "no between-patient variability has been recorded")
  expect_match(conditionMessage(e), "`Attainment`", fixed = TRUE)
  # vancomycin is fitted by /tdm/v1/fit on the generic 35% prior; here it is refused
  attainmentRefused(attainmentRequest(doses = list(list(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg"))),
                    "cannot be computed for vancomycin")
  # recorded but not yet read in its source: refused too, and said
  pkVariabilityTableShipped <- pkVariabilityTable()
  pending <- pkVariabilityTableShipped
  pending$verification[pending$drug == "cefazolin"] <- "pending_verification"
  testthat::local_mocked_bindings(pkVariabilityTable = function() pending)
  attainmentRefused(attainmentRequest(), "has not yet been read in its source")
  expect_false("cefazolin" %in% apiAttainmentDrugs())
  expect_true("cefepime" %in% apiAttainmentDrugs())
  # each is refused before the drug's model is built, and a model that
  # cannot be built for the patient is a 422 that says so
  testthat::local_mocked_bindings(recalculatePK = function(...) stop("no model for this patient"))
  attainmentRefused(attainmentRequest(doses = propofol),
                    "no between-patient variability has been recorded")
  attainmentRefused(attainmentRequest(), "has not yet been read in its source")
  testthat::local_mocked_bindings(pkVariabilityTable = function() pkVariabilityTableShipped)
  attainmentRefused(attainmentRequest(), "could not be built for this patient: no model", 422L)
})

test_that("the attainment API refuses what it cannot run, before a patient is sampled", {
  sampled <- 0
  real <- targetAttainment
  testthat::local_mocked_bindings(targetAttainment = function(...) { sampled <<- sampled + 1; real(...) })
  attainmentRefused(attainmentRequest(samples = 99), "samples")
  attainmentRefused(attainmentRequest(samples = 1001), "samples")
  attainmentRefused(attainmentRequest(samples = 100.5), "whole number")
  attainmentRefused(attainmentRequest(samples = TRUE), "not true or false")
  attainmentRefused(attainmentRequest(seed = -1), "seed")
  attainmentRefused(attainmentRequest(probability = 1), "probability")
  attainmentRefused(attainmentRequest(probability = 0.4), "probability")
  attainmentRefused(attainmentRequest(duration = NULL), "duration")
  attainmentRefused(attainmentRequest(duration = 366, timeUnit = "days"), "365 days")
  two <- attainmentRequest()
  two$doses[[2]]$Drug <- "cefepime"
  attainmentRefused(two, "a probability of target attainment is of one drug")
  attainmentRefused(attainmentRequest(drug = "cefepime"), "`drug` is")
  attainmentRefused(attainmentRequest(doses = list(list(Drug = "cefazolin", Time = 0, Dose = 0, Units = "mg"))),
                    "no dose of cefazolin above 0")
  stopped <- attainmentRequest()
  stopped$doses[[1]]$stopTime <- 5
  attainmentRefused(stopped, "stopTime")
  attainmentRefused(attainmentRequest(output = list(interval = "native")), "no native grid")
  attainmentRefused(attainmentRequest(output = list(interval = 0.001)), "2000 times at most")
  # the work: samples x doses.  A dose every 4 hours for 30 days is 180
  # doses, which 400 samples may have and 1,000 may not
  q4h <- list(list(Drug = "cefazolin", Time = 0, Dose = 1000, Units = "mg q4h"))
  e <- attainmentRefused(attainmentRequest(doses = q4h, duration = 30, timeUnit = "days",
                                           output = list(interval = 1), samples = 1000),
                         "samples x doses")
  expect_match(conditionMessage(e), "181 doses", fixed = TRUE)
  expect_equal(sampled, 0)
})

test_that("a field the endpoint does not read is named, not acted on", {
  out <- attainment(events = list(list(Time = 1, Event = "CPB")), variability = list(clearance = 80),
                    output = list(interval = 1, recovery = TRUE))
  expect_match(paste(out$warnings, collapse = " "), "`events`", fixed = TRUE)
  expect_match(paste(out$warnings, collapse = " "), "`variability`", fixed = TRUE)
  expect_match(paste(out$warnings, collapse = " "), "`recovery`", fixed = TRUE)
  # the variability sampled is the registry's, whatever the request names
  expect_identical(out$timeseries, attainmentBaseline()$timeseries)
  # the covariates the model reads do reach it: a lower creatinine clearance
  # holds the target longer
  renal <- attainmentPatient
  renal$creatinine <- 2.5
  slow <- attainment(patient = renal)
  usual <- attainmentBaseline()$timeseries
  expect_gt(slow$timeseries$Probability[4], usual$Probability[4])   # at 3 hours
  expect_gt(sum(slow$timeseries$P50), sum(usual$P50))
})

test_that("the router serves it, as JSON and as CSV, and the catalog marks its drugs", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  body <- function(r) jsonlite::fromJSON(paste(r$body, collapse = ""))
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/attainment", attainmentRequest())))
  expect_equal(r$status, 200L)
  expect_match(r$headers[["Content-Type"]], "application/json")
  out <- body(r)
  expect_equal(out$timeseries$Time, seq(0, 480, by = 60))
  expect_setequal(names(out$timeseries), c("Time", "Probability", "ProbabilityLow", "ProbabilityHigh",
                                           "P05", "P50", "P95"))
  expect_equal(out$crossing$status, "falls")
  expect_equal(out$attainment$basis, "a priori")
  expect_length(out$caveats, 4)
  expect_type(out$warnings, "list")   # an array, empty
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/attainment", attainmentRequest(),
                                            query = "format=csv")))
  expect_match(r$headers[["Content-Type"]], "text/csv")
  expect_match(paste(r$body, collapse = ""), "ProbabilityLow")
  # a regimen that holds the target, and one that never reaches it: no time,
  # written as null
  for (case in list(list(target = 0.001, status = "held"), list(target = 1e6, status = "never reached"))) {
    r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/attainment",
                                              attainmentRequest(target = case$target))))
    expect_equal(body(r)$crossing$status, case$status)
    expect_match(paste(r$body, collapse = ""), '"time":null', fixed = TRUE)
  }
  # a refusal in the APIs' shape, and a wrong method
  r <- pr$call(rookRequest("POST", "/tdm/v1/attainment",
                           attainmentRequest(levels = list(list(Time = 3, Concentration = 30)))))
  expect_equal(r$status, 400L)
  expect_match(body(r)$error, "a priori calculation", fixed = TRUE)
  r <- pr$call(rookRequest("GET", "/tdm/v1/attainment"))
  expect_equal(r$status, 405L)
  expect_equal(r$headers[["Allow"]], "POST")
  # the catalog
  drugs <- body(pr$call(rookRequest("GET", "/tdm/v1/drugs")))
  expect_type(drugs$Attainment, "logical")
  # A marked row names the drug it is computed AS in AttainmentDrug, which for
  # a combination product is its drawn component (Unasyn -> ampicillin) and for
  # every other drug is itself; that is the name with a model, so it is what
  # the set and the loop below read (PR 1504).
  expect_setequal(drugs$AttainmentDrug[drugs$Attainment], apiAttainmentDrugs())
  expect_true(all(c("cefazolin", "cefepime", "tobramycin", "amikacin") %in% drugs$Drug[drugs$Attainment]))
  expect_false(drugs$Attainment[drugs$Drug == "vancomycin"])
  # every drug the catalog marks can be computed: none is refused for its structure
  for (d in drugs$AttainmentDrug[drugs$Attainment]) {
    X <- suppressMessages(getDrugPK(d, 70, 170, 40, "male", getDrugDefaults(d)))
    expect_null(targetAttainmentProblem(d, X), info = d)
  }
})

test_that("a drug given only as a combination product is computed over HTTP", {
  # Devin's review of PR 1504, reproduced first: THREE gates stood between a
  # Unasyn request and the drug it is drawn as, and a membership test placed
  # after all three was dead code the request never reached.  apiDoses()
  # refuses an ampicillin row (no dose units of its own), and apiTdmDoses()
  # refuses both a `drug` that is not the table's name and a product outright.
  # NB: attainmentRequest() takes the FIRST of two arguments of one name, so an
  # override has to replace `drug` rather than be passed after it
  unasyn <- function(drug = "ampicillin", ...) {
    args <- list(
      doses = list(list(Drug = "Unasyn", Time = 0, Dose = 3, Units = "g over 15 min"),
                   list(Drug = "Unasyn", Time = 4, Dose = 3, Units = "g over 15 min")),
      ...)
    if (!is.null(drug)) args$drug <- drug
    do.call(attainmentRequest, args)
  }
  r <- suppressMessages(apiTdmAttainment(attainmentParsed(unasyn())))
  # the COMPONENT is what is computed, in its own units, at its own threshold
  expect_equal(r$drug$Drug, "ampicillin")
  expect_equal(r$drug$ConcentrationUnits, "mcg/mL")
  expect_equal(r$target$value, 2.4)
  expect_setequal(r$variability$Parameter, c("CL1", "V1"))
  expect_true(all(r$timeseries$Probability >= 0 & r$timeseries$Probability <= 1))

  # naming no drug gives the same answer: after the expansion the table holds
  # the component too
  noName <- suppressMessages(apiTdmAttainment(attainmentParsed(unasyn(drug = NULL))))
  expect_equal(noName$drug$Drug, "ampicillin")
  expect_equal(noName$timeseries, r$timeseries)

  # naming the PRODUCT is refused, honestly: it has no model and no
  # variability row, so it cannot be computed rather than being computed wrong
  e <- tryCatch(suppressMessages(apiTdmAttainment(attainmentParsed(unasyn(drug = "Unasyn")))),
                condition = function(e) conditionMessage(e))
  expect_match(e, "no between-patient variability has been recorded for it", fixed = TRUE)

  # naming a drug the product is not drawn as is refused, and the message says
  # what it IS drawn as
  e <- tryCatch(suppressMessages(apiTdmAttainment(attainmentParsed(unasyn(drug = "cefazolin")))),
                condition = function(e) conditionMessage(e))
  expect_match(e, "which is drawn as ampicillin", fixed = TRUE)

  # the component's own rows are still refused, having no dose units
  e <- tryCatch(suppressMessages(apiTdmAttainment(attainmentParsed(attainmentRequest(
         drug = "ampicillin",
         doses = list(list(Drug = "ampicillin", Time = 0, Dose = 2, Units = "g over 15 min")))))),
                condition = function(e) conditionMessage(e))
  expect_match(e, "is given as Unasyn", fixed = TRUE)
})

test_that("the router serves a product's attainment over POST, end to end", {
  # CodeRabbit asked for this and was right to: the tests above call
  # apiTdmAttainment() directly, and only a POST through the router exercises
  # the whole path a client takes, filters and serialization included.
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  body <- list(
    patient = attainmentPatient, duration = 8, timeUnit = "hours",
    output = list(interval = 1), samples = 100, drug = "ampicillin",
    doses = list(list(Drug = "Unasyn", Time = 0, Dose = 3, Units = "g over 15 min"),
                 list(Drug = "Unasyn", Time = 4, Dose = 3, Units = "g over 15 min")))
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/attainment", body)))
  expect_equal(r$status, 200L)
  answer <- jsonlite::fromJSON(r$body)
  expect_equal(answer$drug$Drug, "ampicillin")
  expect_equal(answer$target$value, 2.4)
  expect_true(all(answer$timeseries$Probability >= 0 & answer$timeseries$Probability <= 1))

  # and the fit refuses the same table over POST, with its own reason
  fit <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/fit", c(
    body[c("patient", "duration", "timeUnit", "doses")],
    list(levels = list(list(Time = 4, Concentration = 20)))))))
  expect_equal(fit$status, 400L)
  expect_match(jsonlite::fromJSON(fit$body)$error, "combination product")
})

test_that("the catalog names the product and the component it is computed as", {
  # Without this a caller cannot discover that ampicillin's attainment can be
  # computed: the component is not dosable, so it is in no catalog, and the
  # product was filtered out as every combination product was.
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  drugs <- jsonlite::fromJSON(pr$call(rookRequest("GET", "/tdm/v1/drugs"))$body)
  expect_true("Unasyn" %in% drugs$Drug)
  expect_true(drugs$Attainment[drugs$Drug == "Unasyn"])
  expect_equal(drugs$AttainmentDrug[drugs$Drug == "Unasyn"], "ampicillin")
  # a product with no computable component is still left out
  expect_false("Zosyn" %in% drugs$Drug)
  # and an ordinary drug names itself
  expect_equal(drugs$AttainmentDrug[drugs$Drug == "cefazolin"], "cefazolin")
  expect_true(is.na(drugs$AttainmentDrug[drugs$Drug == "vancomycin"]))
})

test_that("the catalog reads the variability registry once, not once per drug", {
  # apiAttainmentDrugs() reaches pkVariabilityTable(), which reads and parses
  # the CSV afresh on every call and caches nothing, so asking it per catalog
  # row cost 1.189 s a request against 0.034 s with one read, measured end to
  # end through plumber over this catalog's 384 rows (CodeRabbit's review of
  # PR 1504).  The handler holds the answer in `eligible`.
  skip_if_not_installed("plumber")
  reads <- 0L
  real <- pkVariabilityTable
  local_mocked_bindings(pkVariabilityTable = function(...) {
    reads <<- reads + 1L
    real(...)
  })
  pr <- apiRouter()
  res <- pr$call(rookRequest("GET", "/tdm/v1/drugs"))
  expect_equal(res$status, 200L)
  expect_equal(reads, 1L)
  # and the answer is the same one the per-row reads gave
  drugs <- jsonlite::fromJSON(res$body)
  expect_equal(drugs$AttainmentDrug[drugs$Drug == "Unasyn"], "ampicillin")
  expect_setequal(drugs$AttainmentDrug[drugs$Attainment], apiAttainmentDrugs())
})

test_that("the fit and the schedule still refuse a combination product", {
  # Only the probability of target attainment takes one: a fit and a schedule
  # are of one drug AS DOSED, and a product names two moieties of which only
  # one is modelled.
  doses <- list(list(Drug = "Unasyn", Time = 0, Dose = 3, Units = "g over 15 min"))
  for (path in c("/tdm/v1/fit", "/tdm/v1/schedule")) {
    skip_if_not_installed("plumber")
    pr <- apiRouter()
    body <- list(patient = attainmentPatient, duration = 8, timeUnit = "hours",
                 doses = doses, levels = list(list(Time = 4, Concentration = 20)))
    r <- suppressMessages(pr$call(rookRequest("POST", path, body)))
    expect_equal(r$status, 400L, info = path)
    expect_match(jsonlite::fromJSON(r$body)$error, "combination product", info = path)
  }
})

# an ordinary single-drug request must be untouched by the new argument
test_that("apiTdmDoses(product = TRUE) is a no-op for a drug that is not a product", {
  one <- list(doses = list(list(Drug = "cefazolin", Time = 0, Dose = 2000, Units = "mg")))
  expect_identical(apiTdmDoses(one, "minutes", 480, "a fit"),
                   apiTdmDoses(one, "minutes", 480, "attainment", product = TRUE))
})

test_that("the service's time limit stops a long attainment request", {
  skip_if_not_installed("plumber")
  withr::local_envvar(STANPUMPR_API_MAX_SECONDS = "1")
  pr <- apiRouter()
  started <- Sys.time()
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/attainment", attainmentRequest(samples = 1000))))
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 15)
  expect_equal(r$status, 422L)
  expect_match(jsonlite::fromJSON(r$body)$error, "took longer than this service gives one request (1 s)",
               fixed = TRUE)
  expect_equal(pr$call(rookRequest("GET", "/tdm/v1/health"))$status, 200L)
})
