# The Simulation API's pkMultipliers (R/api.R, simulateDrugsWithCovariates(),
# validateIndividual(), pkParameterProblem()): a patient whose own V1 to CL3
# are multiples of the population model's, with a TCI pump that still plans
# on the population model (Richard Epstein, 2026-12-10)

pkRequest <- function(...) {
  base <- list(
    patient  = list(weight = 70, height = 170, age = 40, sex = "male"),
    duration = 240,
    doses    = data.frame(Drug = "propofol", Time = 0, Dose = 3, Units = "Effect site target"),
    output   = list(interval = 1)
  )
  args <- list(...)
  base[names(args)] <- args
  base
}

expectPkError <- function(code, pattern) {
  err <- tryCatch(code, stanpumpr_api_error = function(e) e)
  expect_s3_class(err, "stanpumpr_api_error")
  expect_match(conditionMessage(err), pattern)
}

# An independent solution: the same schedule into the perturbed patient, a
# linear four-state system advanced by a matrix exponential, at the given ke0
independentCe <- function(rates, weight, p, ke0, times, maximum)
{
  starts <- rates$Time
  ends <- c(starts[-1], maximum)
  mass <- rates$Rate * ifelse(grepl("/kg", rates$Units), weight, 1)
  A <- matrix(0, 5, 5)
  A[1, ] <- c(-(p[["cl1"]] + p[["cl2"]] + p[["cl3"]]) / p[["v1"]], p[["cl2"]] / p[["v2"]], p[["cl3"]] / p[["v3"]], 0, 1)
  A[2, ] <- c(p[["cl2"]] / p[["v1"]], -p[["cl2"]] / p[["v2"]], 0, 0, 0)
  A[3, ] <- c(p[["cl3"]] / p[["v1"]], 0, -p[["cl3"]] / p[["v3"]], 0, 0)
  A[4, ] <- c(ke0 / p[["v1"]], 0, 0, -ke0, 0)
  x <- numeric(5); out <- numeric(length(times)); j <- 1
  for (i in seq_along(starts)) {
    if (ends[i] <= starts[i]) next
    x[5] <- mass[i]
    while (j <= length(times) && times[j] < ends[i] + 1e-9) {
      out[j] <- (expmPade(A * (times[j] - starts[i])) %*% x)[4]; j <- j + 1
    }
    x <- as.vector(expmPade(A * (ends[i] - starts[i])) %*% x)
  }
  out
}

test_that("the pump plans on the population model and the patient is the multiplied one", {
  m <- list(V1 = 0.5, V2 = 1.5, V3 = 0.5, CL1 = 0.5, CL2 = 1, CL3 = 1.5)
  nominal <- apiSimulate(pkRequest())
  r <- apiSimulate(pkRequest(pkMultipliers = list(propofol = m)))
  expect_equal(r$meta$pkMultipliers$propofol, m)
  expect_null(nominal$meta$pkMultipliers)
  # the schedule is the population model's either way
  ev <- data.frame(Time = numeric(0), Event = character(0))
  DT <- data.frame(Drug = "propofol", Time = 0, Dose = 3, Units = "Effect site target")
  a <- simulateDrugsWithCovariates(DT, ev, 70, 170, 40, "male", 240, FALSE)$propofol
  b <- simulateDrugsWithCovariates(DT, ev, 70, 170, 40, "male", 240, FALSE,
         pkMultipliers = list(propofol = c(v1 = 0.5, v2 = 1.5, v3 = 0.5, cl1 = 0.5, cl3 = 1.5)))$propofol
  expect_equal(b$tci$rates, a$tci$rates)
  # the patient's effect site, against an independent solution at the ke0
  # solved from tPeak on the patient's disposition
  PKn <- getDrugPK("propofol", 70, 170, 40, "male")$PK[[1]]
  PKm <- getDrugPK("propofol", 70, 170, 40, "male", individual = list(
    clearance = 1, volume = 1,
    parameters = c(v1 = 0.5, v2 = 1.5, v3 = 0.5, cl1 = 0.5, cl3 = 1.5)))$PK[[1]]
  p <- c(v1 = PKn$v1 * 0.5, v2 = PKn$v2 * 1.5, v3 = PKn$v3 * 0.5,
         cl1 = PKn$cl1 * 0.5, cl2 = PKn$cl2, cl3 = PKn$cl3 * 1.5)
  times <- seq(5, 240, by = 5)
  ref <- independentCe(a$tci$rates, 70, p, PKm$ke0, times, 240)
  got <- r$timeseries$EffectSite[match(times, r$timeseries$Time)]
  expect_lt(max(abs(got / ref - 1)), 1e-6)
  # and it is not the population model's
  pop <- nominal$timeseries$EffectSite[match(times, nominal$timeseries$Time)]
  expect_gt(max(abs(got / pop - 1)), 0.2)
})

test_that("multipliers of 1 change nothing, and the parameters are case-insensitive", {
  a <- apiSimulate(pkRequest())
  b <- apiSimulate(pkRequest(pkMultipliers = list(propofol = list(v1 = 1, cl1 = 1))))
  expect_equal(b$timeseries, a$timeseries)
})

test_that("pkMultipliers refuses what it cannot apply", {
  expectPkError(apiSimulate(pkRequest(pkMultipliers = list(fentanyl = list(V1 = 2)))), "does not dose")
  expectPkError(apiSimulate(pkRequest(pkMultipliers = list(propofol = list(V4 = 2)))), "takes V1")
  expectPkError(apiSimulate(pkRequest(pkMultipliers = list(propofol = list(V1 = 0)))), "must be a number")
  expectPkError(apiSimulate(pkRequest(pkMultipliers = list(propofol = list(V1 = 21)))), "must be a number")
  expectPkError(apiSimulate(pkRequest(pkMultipliers = "x")), "must be a JSON object")
  # a drug without a plain mammillary model
  expectPkError(apiSimulate(pkRequest(
    doses = data.frame(Drug = "phenytoin", Time = 0, Dose = 100, Units = "mg"),
    pkMultipliers = list(phenytoin = list(V1 = 2)))), "not available for phenytoin")
})

test_that("ke0 is solved again from the model's tPeak on the patient's disposition", {
  X <- getDrugPK("propofol", 70, 170, 40, "male")
  PKn <- X$PK[[1]]
  PKm <- getDrugPK("propofol", 70, 170, 40, "male",
                   individual = list(clearance = 1, volume = 1, parameters = c(v1 = 2, cl1 = 0.5)))$PK[[1]]
  expect_equal(PKm$v1, 2 * PKn$v1)
  expect_equal(PKm$cl1, 0.5 * PKn$cl1)
  expect_equal(PKm$v2, PKn$v2)
  # a different ke0, the same time to peak effect after a bolus
  expect_gt(abs(PKm$ke0 / PKn$ke0 - 1), 0.1)
  peak <- function(P) effectSitePeakTime(
    c(P$p_coef_bolus_l1, P$p_coef_bolus_l2, P$p_coef_bolus_l3),
    c(P$lambda_1, P$lambda_2, P$lambda_3), P$ke0)
  expect_equal(peak(PKm), X$tPeak, tolerance = 1e-4)
  expect_equal(peak(PKn), X$tPeak, tolerance = 1e-4)
})

test_that("the flat formats carry the multipliers as text", {
  r <- apiSimulate(pkRequest(duration = 10, pkMultipliers = list(propofol = list(V1 = 0.5, CL1 = 2))))
  xml <- apiFormatResult(r, "xml")
  expect_match(paste(xml, collapse = ""), "pkMultipliers=\"propofol: V1=0.5, CL1=2\"", fixed = TRUE)
})
