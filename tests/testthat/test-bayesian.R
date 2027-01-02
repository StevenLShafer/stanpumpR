# The Bayesian update (R/bayesian.R, R/bayesian-server.R): the maximum a
# posteriori estimate of a drug's clearance and volume from measured
# concentrations.  Drafted by Claude Code, 2026-11-13, at the request of
# Steven L. Shafer.

local_mocked_bindings(outputComments = function(...) {})

patient <- list(age = 50, weight = 70, height = 170, sex = "male")
noEvents <- data.frame(Time = numeric(0), Event = character(0))

priorDrugs <- function(DT) {
  recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = patient$age, weight = patient$weight,
                height = patient$height, sex = patient$sex)
}
rebuildFor <- function(DT) {
  function(drug, individual) {
    recalculatePK(NULL, getDrugDefaultsGlobal(), DT[DT$Drug == drug, , drop = FALSE],
                  age = patient$age, weight = patient$weight, height = patient$height,
                  sex = patient$sex, individual = individual)[[drug]]
  }
}

# Vancomycin, 1 g over an hour every 12 hours, four doses
vancomycinDT <- function() {
  data.frame(Drug = "vancomycin", Time = c(0, 60, 720, 780, 1440, 1500, 2160, 2220),
             Dose = rep(c(1000, 0), 4), Units = "mg/hr", stringsAsFactors = FALSE)
}

# The drug's plotted plasma concentration at `times` (minutes), for a set of
# individual factors (NULL for the model's patient)
plasmaAt <- function(DT, drug, times, individual = NULL) {
  drugs <- recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = patient$age,
                         weight = patient$weight, height = patient$height, sex = patient$sex,
                         individual = if (!is.null(individual)) stats::setNames(list(individual), drug))
  out <- withOutputTimes(times, processdoseTable(DT, noEvents, drugs, max(times) + 1, FALSE))
  wide <- out[[drug]]$wide
  wide$Plasma[match(times, wide$Time)]
}

test_that("the individual scales volumes and intercompartmental clearances together", {
  model <- getDrugPK("amiodarone", 70, 170, 50, "male")
  updated <- getDrugPK("amiodarone", 70, 170, 50, "male",
                       individual = list(clearance = 0.6, volume = 1.3))
  a <- model$PK$default
  b <- updated$PK$default
  expect_equal(b$v1, 1.3 * a$v1)
  expect_equal(b$v2, 1.3 * a$v2)
  expect_equal(b$cl1, 0.6 * a$cl1)
  expect_equal(b$cl2, 1.3 * a$cl2)
  # The distribution rate constants are the model's (BAYES.C held them fixed)
  expect_equal(b$k12, a$k12)
  expect_equal(b$k21, a$k21)
  expect_equal(b$k10, a$k10 * 0.6 / 1.3)
  expect_equal(updated$individual, list(clearance = 0.6, volume = 1.3))
  # The metabolite's formation moves with the parent's k10
  X <- individualizeModel(amiodarone(70, 170, 50, "male"), list(clearance = 0.6, volume = 1.3))
  expect_equal(X$metabolite$kFormation, amiodarone(70, 170, 50, "male")$metabolite$kFormation * 0.6 / 1.3)
})

test_that("parallel systems and saturable elimination take the same factors", {
  ind <- list(clearance = 0.5, volume = 2)
  w <- warfarin(70, 170, 50, "male")
  wi <- individualizeModel(w, ind)
  expect_equal(wi$PK$default$cl1, 0.5 * w$PK$default$cl1)
  expect_equal(wi$parallelSystems[[1]]$PK$default$cl1, 0.5 * w$parallelSystems[[1]]$PK$default$cl1)
  expect_equal(wi$parallelSystems[[1]]$PK$default$v1, 2 * w$parallelSystems[[1]]$PK$default$v1)
  # the INR link is the model's
  expect_identical(wi$inr, w$inr)

  p <- phenytoin(70, 170, 50, "male")
  pi <- individualizeModel(p, ind)
  expect_equal(pi$michaelisMenten$vmax, 0.5 * p$michaelisMenten$vmax)
  expect_equal(pi$michaelisMenten$km, p$michaelisMenten$km)
  expect_equal(pi$PK$default$v1, 2 * p$PK$default$v1)
  # absorption is the model's
  expect_identical(pi$oralFormulations, p$oralFormulations)
  expect_equal(pi$PK$default$ka_PO, p$PK$default$ka_PO)

  # a target capacity held as an amount moves with the volume
  v <- vildagliptin(70, 170, 50, "male")
  vi <- individualizeModel(v, ind)
  expect_equal(vi$michaelisMenten$targetBinding$rmaxCentral, 2 * v$michaelisMenten$targetBinding$rmaxCentral)
  expect_equal(vi$michaelisMenten$targetBinding$kd, v$michaelisMenten$targetBinding$kd)

  # the clearance an induced enzyme multiplies moves with the clearance
  # (suzetrigine, ifosfamide); the enzyme's own constants are the model's
  s <- suzetrigine(70, 170, 50, "male")
  si <- individualizeModel(s, ind)
  expect_equal(si$michaelisMenten$autoinduction$cl, 0.5 * s$michaelisMenten$autoinduction$cl)
  expect_equal(si$michaelisMenten$autoinduction$kEnz, s$michaelisMenten$autoinduction$kEnz)
  expect_equal(si$michaelisMenten$autoinduction$ec50, s$michaelisMenten$autoinduction$ec50)
  expect_identical(si$michaelisMenten$metabolite, s$michaelisMenten$metabolite)
})

test_that("the model's own patient is the model, and nonsense is refused", {
  expect_null(validateIndividual(NULL, "x"))
  expect_null(validateIndividual(list(clearance = 1, volume = 1), "x"))
  expect_error(validateIndividual(list(clearance = 0, volume = 1), "fentanyl"), "fentanyl")
  expect_error(validateIndividual(list(clearance = Inf, volume = 1), "x"))
  expect_error(validateIndividual(list(clearance = 1), "x"))
  expect_identical(getDrugPK("fentanyl", 70, 170, 50, "male",
                             individual = list(clearance = 1, volume = 1)),
                   getDrugPK("fentanyl", 70, 170, 50, "male"))
})

test_that("the variabilities are log-normal and the objective is Vozeh's", {
  expect_equal(bayesianSD(25), sqrt(log(1 + 0.25^2)))
  expect_equal(bayesianSD(5), sqrt(log(1 + 0.05^2)))
  # Half and twice the prediction are equally far
  expect_equal(bayesianObjective(c(0, 0), 2, 1, 1, 0.1), bayesianObjective(c(0, 0), 0.5, 1, 1, 0.1))
  expect_equal(bayesianObjective(c(0.1, -0.2), c(2, 3), c(2.2, 2.7), 0.25, 0.05),
               (0.01 + 0.04) / 0.0625 + (log(2 / 2.2)^2 + log(3 / 2.7)^2) / 0.0025)
  expect_equal(bayesianObjective(c(0, 0), 1, 0, 1, 1), Inf)
  expect_equal(bayesianObjective(c(0, 0), 1, NA, 1, 1), Inf)
  # Clearance's and volume's own omegas, in the order of the etas; one value
  # serves both, as it did before the split (2026-12-13)
  expect_equal(bayesianObjective(c(0.1, -0.2), c(2, 3), c(2.2, 2.7), c(0.25, 0.5), 0.05),
               0.01 / 0.0625 + 0.04 / 0.25 + (log(2 / 2.2)^2 + log(3 / 2.7)^2) / 0.0025)
  expect_equal(bayesianObjective(c(0.1, -0.2), c(2, 3), c(2.2, 2.7), c(0.25, 0.25), 0.05),
               bayesianObjective(c(0.1, -0.2), c(2, 3), c(2.2, 2.7), 0.25, 0.05))
})

test_that("clearance and volume each take their own between-patient variability", {
  # One slider served both until 2026-12-13 (Steven L. Shafer: "Split the
  # Bayesian slider into clearance and volume")
  DT <- vancomycinDT()
  times <- c(690, 780, 900)
  measured <- plasmaAt(DT, "vancomycin", times, list(clearance = 0.6, volume = 1.3))
  obs <- data.frame(Drug = "vancomycin", Time = times, Concentration = measured)
  fit <- function(...)
    bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, ..., rebuild = rebuildFor(DT))$fits$vancomycin
  omegaOf <- function(f) f$key$omega
  # With neither given, each its own default
  expect_equal(omegaOf(fit()), c(bayesianSD(BAYES_PK_VARIABILITY_DEFAULT),
                                 bayesianSD(BAYES_VOLUME_VARIABILITY_DEFAULT)))
  # A call that gives the one value, by name or by position, as every call
  # did before the split, uses it for both
  expect_equal(omegaOf(fit(pkVariability = 60)), rep(bayesianSD(60), 2))
  positional <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, 60, 23,
                                    rebuild = rebuildFor(DT))$fits$vancomycin
  expect_equal(omegaOf(positional), rep(bayesianSD(60), 2))
  expect_equal(omegaOf(fit(pkVariability = 60, volumeVariability = 10)),
               c(bayesianSD(60), bayesianSD(10)))
  # Each holds its own factor: a narrow volume variability keeps the volume
  # near the model's and lets the clearance move, and the other way round
  narrowV <- fit(pkVariability = 100, volumeVariability = 5)
  narrowCL <- fit(pkVariability = 5, volumeVariability = 100)
  # (0.829 and 1.007; 0.989 and 1.065)
  expect_lt(abs(log(narrowV$volume)), 0.02)
  expect_lt(abs(log(narrowCL$clearance)), 0.02)
  expect_gt(abs(log(narrowV$clearance)), 5 * abs(log(narrowCL$clearance)))
  expect_gt(abs(log(narrowCL$volume)), 5 * abs(log(narrowV$volume)))
  # and a new volume variability alone is a new estimate
  expect_false(identical(fit(pkVariability = 35, volumeVariability = 35)$volume,
                         fit(pkVariability = 35, volumeVariability = 80)$volume))
})

test_that("a link made with the single between-patient slider sets the volume's too", {
  # Its value was the volume's as well as the clearance's
  expect_equal(bayesVolumeFromLink(list(bayesPKVariability = 60)), 60)
  expect_equal(bayesVolumeFromLink(list(bayesPKVariability = "60")), 60)
  expect_equal(bayesVolumeFromLink(list(bayesPKVariability = 500)), BAYES_VOLUME_VARIABILITY_MAX)
  # A link that carries the volume's own, or no variability, or one that is
  # not a number, is left to the slider
  expect_null(bayesVolumeFromLink(list(bayesPKVariability = 60, bayesVolumeVariability = 20)))
  expect_null(bayesVolumeFromLink(list(weight = 70)))
  expect_null(bayesVolumeFromLink(list(bayesPKVariability = "abc")))
  expect_null(bayesVolumeFromLink(list(bayesPKVariability = list(60, 70))))
  expect_null(bayesVolumeFromLink(list(bayesPKVariability = c(60, 70))))
  expect_null(bayesVolumeFromLink("bayesPKVariability"))
  expect_null(bayesVolumeFromLink(NULL))
  # a name that only begins with the volume's is not the volume's
  expect_equal(bayesVolumeFromLink(list(bayesPKVariability = 60, bayesVolume = 20)), 60)
})

test_that("bayesianObservations() keeps complete, positive rows", {
  obs <- data.frame(Drug = c("vancomycin", "", "vancomycin", "vancomycin", "warfarin"),
                    Time = c("690", "100", "", "780", "-5"),
                    Concentration = c("9", "1", "2", "0", "2"), stringsAsFactors = FALSE)
  out <- bayesianObservations(obs)
  expect_equal(nrow(out), 1)
  expect_equal(out$Time, 690)
  expect_equal(out$Concentration, 9)
  expect_equal(nrow(bayesianObservations(NULL)), 0)
  expect_equal(nrow(bayesianObservations(data.frame(x = 1))), 0)
})

test_that("measurements made by a known individual give that individual back", {
  DT <- vancomycinDT()
  times <- c(30, 90, 240, 690, 750, 900, 1400, 2150, 2400, 2800)
  truth <- list(clearance = 0.6, volume = 1.3)
  measured <- plasmaAt(DT, "vancomycin", times, truth)
  obs <- data.frame(Drug = "vancomycin", Time = times, Concentration = measured)
  # A broad prior and a tight residual: the data decide
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, pkVariability = 100,
                             residualVariability = 1, rebuild = rebuildFor(DT))
  fit <- res$fits$vancomycin
  expect_true(fit$converged)
  expect_equal(fit$clearance, 0.6, tolerance = 0.01)
  expect_equal(fit$volume, 1.3, tolerance = 0.01)
  expect_equal(fit$observations$Individual, measured, tolerance = 0.005)
  expect_length(res$problems, 0)
})

# mapbayr 0.10.2 (Le Louedec 2021) on mrgsolve 2.0.1, run 2026-11-13 on the
# same two-compartment vancomycin model (the library's at 70 kg, 170 cm, 50
# years, male), the same doses, the same log-normal priors (omega^2 =
# log(1 + 0.25^2) on CL and on V1, Q and V2 together) and a log-transformed
# residual error (sigma^2 = log(1 + 0.05^2)): ETA 0.6111885 and 0.7970002
# as factors.  The live comparison below reruns it where mapbayr is installed.
# The mapbayr run used the library's vancomycin as it was on 2026-11-13.
# Since 2026-11-19 its Q is anchored at Thomson 2009's cohort (A2-F4), which
# moves Q for this patient by the cohort's clearance factor; the two
# comparisons below hold the model mapbayr was given, so that they keep
# checking the search and not the model's revision.
vancomycinAsMapbayrRan <- local({
  current <- vancomycin
  factor <- cohortFactorsIndependent(VANCOMYCIN_COHORT)$clearance
  f <- function() {
    x <- do.call(current, as.list(environment()))
    if (isTRUE(adjustToFFM)) x$PK$default$cl2 <- x$PK$default$cl2 * factor
    x
  }
  formals(f) <- formals(current)
  f
})

mapbayrCase <- list(
  times = c(11.5, 13, 35.5) * 60,
  concentrations = c(9, 32, 14),
  clearance = 0.6111885,
  volume = 0.7970002,
  individual = c(8.355861, 32.387775, 14.463835),
  population = c(5.316084, 24.300841, 8.614497)
)

test_that("the estimate agrees with mapbayr's", {
  local_mocked_bindings(vancomycin = vancomycinAsMapbayrRan)
  DT <- vancomycinDT()
  obs <- data.frame(Drug = "vancomycin", Time = mapbayrCase$times,
                    Concentration = mapbayrCase$concentrations)
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, 25, 5, rebuild = rebuildFor(DT))
  fit <- res$fits$vancomycin
  expect_equal(fit$clearance, mapbayrCase$clearance, tolerance = 1e-5)
  expect_equal(fit$volume, mapbayrCase$volume, tolerance = 1e-5)
  expect_equal(fit$observations$Individual, mapbayrCase$individual, tolerance = 1e-5)
  expect_equal(fit$observations$Population, mapbayrCase$population, tolerance = 1e-6)
  # The updated drug and the model's beside it
  expect_equal(res$drugs$vancomycin$bayesian$clearance, fit$clearance)
  companion <- res$drugs[["vancomycin (population)"]]
  expect_equal(companion$companionOf, "vancomycin")
  expect_null(companion$individual)
  expect_false(identical(companion$Color, res$drugs$vancomycin$Color))
  expect_equal(alternativeModelParent(c("vancomycin (population)", "vancomycin (population) TCI")),
               c("vancomycin", "vancomycin TCI"))
  # Only the ratio of the variabilities matters
  res2 <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, 50, 10, rebuild = rebuildFor(DT))
  expect_equal(res2$fits$vancomycin$clearance, fit$clearance, tolerance = 0.01)
})

# mapbayr and mrgsolve are in Suggests for this block alone (2027-01-02), so the
# package check installs both and runs it; until then it was skipped there.
# mrgsolve compiles the model as the block runs, so it needs a C++ compiler.
test_that("the estimate agrees with mapbayr's, run live", {
  skip_on_cran()
  skip_if_not_installed("mapbayr")
  skip_if_not_installed("mrgsolve")
  local_mocked_bindings(vancomycin = vancomycinAsMapbayrRan)
  s <- getDrugPK("vancomycin", 70, 170, 50, "male")$PK$default
  omega2 <- log(1 + 0.25^2)
  code <- sprintf(paste(
    "$PARAM TVCL = %.15g, TVV1 = %.15g, TVQ = %.15g, TVV2 = %.15g, ETA1 = 0, ETA2 = 0",
    "$OMEGA %.15g %.15g", "$SIGMA 0 %.15g",
    "$CMT @annotated", "CENT : central [ADM, OBS]", "PERI : peripheral",
    "$MAIN", "double CL = TVCL * exp(ETA(1) + ETA1);", "double V1 = TVV1 * exp(ETA(2) + ETA2);",
    "double Q = TVQ * exp(ETA(2) + ETA2);", "double V2 = TVV2 * exp(ETA(2) + ETA2);",
    "$ODE", "dxdt_CENT = -CL/V1*CENT - Q/V1*CENT + Q/V2*PERI;", "dxdt_PERI = Q/V1*CENT - Q/V2*PERI;",
    "$TABLE", "double CP = CENT/V1;", "double DV = CP * exp(EPS(2));", "$CAPTURE DV CP", sep = "\n"),
    s$cl1 * 60, s$v1, s$cl2 * 60, s$v2, omega2, omega2, log(1 + 0.05^2))
  mod <- mrgsolve::mcode("stanpumpRbayesxcheck", code, quiet = TRUE)
  data <- data.frame(ID = 1, time = c(0, 12, 24, 36, mapbayrCase$times / 60),
                     evid = c(1, 1, 1, 1, 0, 0, 0), amt = c(rep(1000, 4), 0, 0, 0),
                     rate = c(rep(1000, 4), 0, 0, 0), cmt = 1, mdv = c(1, 1, 1, 1, 0, 0, 0),
                     DV = c(NA, NA, NA, NA, mapbayrCase$concentrations))
  data <- data[order(data$time, -data$evid), ]
  est <- mapbayr::mapbayest(mod, data = data, verbose = FALSE, progress = FALSE)
  eta <- unlist(mapbayr::get_eta(est))
  expect_equal(unname(exp(eta)), c(mapbayrCase$clearance, mapbayrCase$volume), tolerance = 1e-5)
})

test_that("measurements that cannot be used are said, and fits are reused", {
  DT <- vancomycinDT()
  obs <- data.frame(Drug = c("vancomycin", "vancomycin", "fentanyl"),
                    Time = c(0, 780, 60), Concentration = c(3, 30, 1))
  calls <- 0
  rebuild <- function(drug, individual) { calls <<- calls + 1; rebuildFor(DT)(drug, individual) }
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuild)
  expect_match(res$problems, "fentanyl is not in the dose table", all = FALSE)
  expect_match(res$problems, "vancomycin: 1 measurement at or before the first dose is not used",
               all = FALSE)
  expect_equal(nrow(res$fits$vancomycin$observations), 1)
  # Unchanged inputs: the estimate is reused, and only the updated drug is rebuilt
  calls <- 0
  again <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuild, fits = res$fits)
  expect_equal(calls, 1)
  expect_identical(again$fits$vancomycin$clearance, res$fits$vancomycin$clearance)
  # A new variability is a new estimate
  calls <- 0
  third <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, pkVariability = 50,
                               rebuild = rebuild, fits = res$fits)
  expect_gt(calls, 1)
  # Nothing measured: the drugs as they were
  none <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs[0, ], rebuild = rebuild)
  expect_identical(none$drugs, priorDrugs(DT))
})

test_that("a dose or an event after the last measurement does not run the fit again", {
  # The fit simulates to a minute past the last level, so it is given, and
  # keyed on, only the rows before that (bayesianFitTables()).  Keyed on the
  # whole dose table, every dose added after a level searched again to the
  # same estimate (Steven L. Shafer's request of 2026-12-11,
  # docs/tdm-dose-schedule.md).
  DT <- vancomycinDT()
  obs <- data.frame(Drug = "vancomycin", Time = c(700, 2150), Concentration = c(9, 14))
  first <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT))
  # ... the first of them in the minute between the last level and the
  # fit's horizon, which the first build still keyed on (CodeRabbit on PR
  # 1267)
  later <- rbind(DT, data.frame(Drug = "vancomycin", Time = c(2150.5, 2880, 2940, 3600),
                                Dose = c(500, 1500, 0, 750),
                                Units = c("mg", "mg/hr", "mg/hr", "mg bid")))
  laterEvents <- data.frame(Time = 3000, Event = "CPB Start")
  fitted <- 0
  again <- bayesianUpdateDrugs(priorDrugs(later), later, laterEvents, obs,
                               rebuild = rebuildFor(later), fits = first$cache,
                               onFit = function(drug) fitted <<- fitted + 1)
  expect_equal(fitted, 0)
  expect_identical(again$fits$vancomycin$clearance, first$fits$vancomycin$clearance)
  expect_identical(again$fits$vancomycin$volume, first$fits$vancomycin$volume)
  # The trimmed tables are what the fit read anyway: the same estimate as
  # the fit given the whole table
  omega <- bayesianSD(BAYES_PK_VARIABILITY_DEFAULT)
  sigma <- bayesianSD(BAYES_RESIDUAL_VARIABILITY_DEFAULT)
  horizon <- bayesianFitHorizon(obs$Time)
  expect_equal(horizon, 2151)
  trimmed <- bayesianFitTables(later, laterEvents, max(obs$Time))
  # The fourth dose, at 2160, follows the last level too; the rows kept are
  # numbered afresh, the key comparing row names
  kept <- DT[DT$Time <= max(obs$Time), ]
  rownames(kept) <- NULL
  expect_identical(trimmed$DT, kept)
  expect_equal(nrow(trimmed$ET), 0)
  # (to the search's own tolerance: the bolus half a minute after the last
  # level is on the time line the whole table simulates, which moves where
  # the search stops by 1e-8, not the predictions at the levels)
  whole <- bayesianFitDrug("vancomycin", priorDrugs(later), later, laterEvents, obs,
                           omega, sigma, rebuildFor(later))
  expect_equal(whole$clearance, first$fits$vancomycin$clearance, tolerance = 1e-6)
  expect_equal(whole$volume, first$fits$vancomycin$volume, tolerance = 1e-6)
  expect_equal(whole$observations$Individual, first$fits$vancomycin$observations$Individual,
               tolerance = 1e-6)
  # A dose before the last level is a new fit
  earlier <- DT
  earlier$Dose[earlier$Time == 1440] <- 1250
  fitted <- 0
  changed <- bayesianUpdateDrugs(priorDrugs(earlier), earlier, noEvents, obs,
                                 rebuild = rebuildFor(earlier), fits = first$cache,
                                 onFit = function(drug) fitted <<- fitted + 1)
  expect_equal(fitted, 1)
  expect_false(isTRUE(all.equal(changed$fits$vancomycin$clearance,
                                first$fits$vancomycin$clearance)))
  # A row whose time is not a number is kept, as simCpCe() keeps it
  odd <- rbind(DT, data.frame(Drug = "vancomycin", Time = NA, Dose = 1, Units = "mg"))
  expect_equal(nrow(bayesianFitTables(odd, noEvents, 9)$DT), 2)
})

test_that("an event after the last measurement moves no prediction, and one before it does", {
  # An infant's dexmedetomidine (Zuppa) switches its PK at bypass, so an
  # event after the horizon took simCpCe() down the event engine, which
  # computes the same concentrations as the plain one
  infant <- list(age = 0.5, weight = 7, height = 65, sex = "male")
  drugsFor <- function(DT, individual = NULL)
    recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = infant$age, weight = infant$weight,
                  height = infant$height, sex = infant$sex, individual = individual)
  rebuild <- function(drug, individual)
    drugsFor(DT[DT$Drug == drug, , drop = FALSE], individual)[[drug]]
  DT <- data.frame(Drug = "dexmedetomidine", Time = c(0, 10), Dose = c(1, 0.5),
                   Units = c("mcg/kg", "mcg/kg/hr"), stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "dexmedetomidine", Time = c(30, 90), Concentration = c(0.4, 0.35))
  bypass <- data.frame(Time = c(120, 200), Event = c("CPB Start", "CPB End"))
  drugs <- drugsFor(DT)
  expect_gt(length(drugs$dexmedetomidine$pkEvents), 1)
  omega <- bayesianSD(BAYES_PK_VARIABILITY_DEFAULT)
  sigma <- bayesianSD(BAYES_RESIDUAL_VARIABILITY_DEFAULT)
  whole <- bayesianFitDrug("dexmedetomidine", drugs, DT, bypass, obs, omega, sigma, rebuild)
  trimmed <- bayesianFitTables(DT, bypass, max(obs$Time))
  read <- bayesianFitDrug("dexmedetomidine", drugs, trimmed$DT, trimmed$ET, obs, omega,
                          sigma, rebuild)
  expect_equal(read$clearance, whole$clearance, tolerance = 1e-8)
  expect_equal(read$volume, whole$volume, tolerance = 1e-8)
  expect_equal(read$observations$Individual, whole$observations$Individual, tolerance = 1e-8)
  first <- bayesianUpdateDrugs(drugs, DT, noEvents, obs, rebuild = rebuild)
  fitted <- 0
  count <- function(drug) fitted <<- fitted + 1
  bayesianUpdateDrugs(drugs, DT, bypass, obs, rebuild = rebuild, fits = first$cache,
                      onFit = count)
  expect_equal(fitted, 0)
  during <- bayesianUpdateDrugs(drugs, DT, data.frame(Time = 60, Event = "CPB Start"), obs,
                                rebuild = rebuild, fits = first$cache, onFit = count)
  expect_equal(fitted, 1)
  expect_false(isTRUE(all.equal(during$fits$dexmedetomidine$clearance,
                                first$fits$dexmedetomidine$clearance)))
})

test_that("a drug dosed only after the last measurement is not part of the fit", {
  # With the antiseizure interactions on, valproate started after
  # lamotrigine's level cannot have reached it
  DT <- data.frame(Drug = "lamotrigine", Time = 0, Dose = 100, Units = "mg PO bid",
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "lamotrigine", Time = 5 * 1440 - 30, Concentration = 2.5)
  first <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT),
                               antiseizureInteractions = TRUE)
  later <- rbind(DT, data.frame(Drug = "valproate", Time = 7 * 1440, Dose = 500,
                                Units = "mg PO DR bid"))
  fitted <- 0
  again <- bayesianUpdateDrugs(priorDrugs(later), later, noEvents, obs,
                               rebuild = rebuildFor(later), antiseizureInteractions = TRUE,
                               fits = first$cache, onFit = function(drug) fitted <<- fitted + 1)
  expect_equal(fitted, 0)
  expect_identical(again$fits$lamotrigine$clearance, first$fits$lamotrigine$clearance)
  whole <- bayesianFitDrug("lamotrigine", priorDrugs(later), later, noEvents, obs,
                           bayesianSD(BAYES_PK_VARIABILITY_DEFAULT),
                           bayesianSD(BAYES_RESIDUAL_VARIABILITY_DEFAULT),
                           rebuildFor(later), antiseizureInteractions = TRUE)
  expect_equal(whole$clearance, first$fits$lamotrigine$clearance, tolerance = 1e-12)
})

test_that("a target set after the last measurement is still the library model's pump", {
  # The fit no longer reads the target, but the individual drawn after it
  # still receives the rates the library's model chose (see the header)
  DT <- data.frame(Drug = "propofol", Time = 0, Dose = 2, Units = "mg/kg",
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "propofol", Time = 20, Concentration = 1)
  first <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT),
                               maximum = 120)
  expect_null(first$drugs$propofol$tciModel)
  later <- rbind(DT, data.frame(Drug = "propofol", Time = 40, Dose = 3, Units = TCI_UNIT_EFFECT))
  fitted <- 0
  again <- bayesianUpdateDrugs(priorDrugs(later), later, noEvents, obs,
                               rebuild = rebuildFor(later), maximum = 120, fits = first$cache,
                               onFit = function(drug) fitted <<- fitted + 1)
  expect_equal(fitted, 0)
  expect_false(is.null(again$drugs$propofol$tciModel))
  expect_identical(again$fits$propofol$clearance, first$fits$propofol$clearance)
})

test_that("a parent's population line forms no metabolite of its own", {
  DT <- data.frame(Drug = "amiodarone", Time = 0, Dose = 400, Units = "mg/day PO",
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "amiodarone", Time = c(7, 21) * 1440, Concentration = c(0.8, 1.3))
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT))
  expect_true("amiodarone (population)" %in% names(res$drugs))
  updated <- processdoseTable(DT, noEvents, res$drugs, 30 * 1440, FALSE)
  # desethylamiodarone is what the updated amiodarone forms, and only that
  alone <- res$drugs[setdiff(names(res$drugs), "amiodarone (population)")]
  expected <- processdoseTable(DT, noEvents, alone, 30 * 1440, FALSE)
  expect_equal(updated$desethylamiodarone$wide, expected$desethylamiodarone$wide)
  expect_identical(updated$desethylamiodarone$formedFrom, "amiodarone")
})

test_that("warfarin is updated from its INR", {
  DT <- data.frame(Drug = "warfarin", Time = 0, Dose = 5, Units = "mg PO qd",
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "warfarin", Time = c(5, 10) * 1440 + 480, Concentration = c(1.8, 2.2))
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT))
  fit <- res$fits$warfarin
  expect_true(fit$converged)
  o <- fit$observations
  # The model's INR is above the measured, so the patient clears more
  expect_true(all(o$Population > o$Measured))
  expect_gt(fit$clearance, 1)
  expect_lt(sum(log(o$Individual / o$Measured)^2), sum(log(o$Population / o$Measured)^2) / 10)
  expect_equal(res$drugs$warfarin$parallelSystems[[1]]$PK$default$cl1,
               fit$clearance * priorDrugs(DT)$warfarin$parallelSystems[[1]]$PK$default$cl1)
})

test_that("the table's text is read in the format it was typed in", {
  rows <- data.frame(Drug = c("vancomycin", "vancomycin", "vancomycin"),
                     Time = c("11.5", "13", ""), Concentration = c("9", "32", "5"),
                     stringsAsFactors = FALSE)
  obs <- bayesRowsToObservations(rows, timeFormat("hours", "relative"), "08:00")
  expect_equal(obs$Time, c(690, 780))
  clock <- data.frame(Drug = "vancomycin", Time = "19:30", Concentration = "9",
                      stringsAsFactors = FALSE)
  expect_equal(bayesRowsToObservations(clock, timeFormat("hours", "clock"), "08:00")$Time, 690)
  # Converted through minutes when the format changes; unreadable text kept
  shown <- bayesRowsInFormat(rbind(rows, data.frame(Drug = "vancomycin", Time = "x", Concentration = "1")),
                             timeFormat("hours", "relative"), timeFormat("minutes", "relative"), "08:00")
  expect_equal(shown$Time, c("690", "780", "", "x"))
  back <- bayesObservationsToRows(obs, timeFormat("hours", "relative"), "08:00")
  expect_equal(back$Time, c("11.5", "13"))
  expect_equal(back$Concentration, c("9", "32"))
})

test_that("a bookmark's measurements are read as untrusted input", {
  drugsKnown <- getDrugDefaultsGlobal()$Drug
  good <- data.frame(Drug = "vancomycin", Time = 690, Concentration = 9)
  r <- restoredBayesObservations(good, drugsKnown)
  expect_false(r$changed)
  expect_equal(r$table$Time, 690)
  r <- restoredBayesObservations(data.frame(Drug = c("vancomycin", "<script>"),
                                            Time = c(690, 1), Concentration = c(9, 1)), drugsKnown)
  expect_true(r$changed)
  expect_equal(r$table$Drug, "vancomycin")
  expect_true(restoredBayesObservations("abc", drugsKnown)$changed)
  expect_equal(nrow(restoredBayesObservations("abc", drugsKnown)$table), 0)
  many <- data.frame(Drug = "vancomycin", Time = seq_len(100), Concentration = 1)
  r <- restoredBayesObservations(many, drugsKnown)
  expect_equal(nrow(r$table), MAX_BAYES_OBSERVATIONS)
  expect_true(r$changed)
  expect_false(restoredBayesObservations(NULL, drugsKnown)$changed)
})

test_that("the plot draws the measurements on their drug's panel", {
  DT <- vancomycinDT()
  obs <- data.frame(Drug = "vancomycin", Time = mapbayrCase$times,
                    Concentration = mapbayrCase$concentrations)
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT))
  drugs <- processdoseTable(DT, noEvents, res$drugs, 2880, FALSE)
  plot <- simulationPlot(drugs, noEvents, getDrugDefaultsGlobal(), getEventDefaults(),
                         xBreaks = seq(0, 2880, 480), xLabels = seq(0, 48, 8),
                         plasmaLinetype = "solid", effectsiteLinetype = "blank",
                         observations = obs)
  layers <- vapply(plot$plotObject$layers, function(l) class(l$geom)[1], "")
  expect_true("GeomPoint" %in% layers)
  points <- plot$plotObject$layers[[which(layers == "GeomPoint")]]$data
  expect_equal(points$Time, mapbayrCase$times)
  # the population line is drawn in the same panel
  expect_true("vancomycin (population)" %in% plot$plotResults$Drug)
  # not under normalization
  normalized <- simulationPlot(drugs, noEvents, getDrugDefaultsGlobal(), getEventDefaults(),
                               xBreaks = seq(0, 2880, 480), xLabels = seq(0, 48, 8),
                               plasmaLinetype = "solid", effectsiteLinetype = "blank",
                               normalization = "Peak plasma", observations = obs)
  layers <- vapply(normalized$plotObject$layers, function(l) class(l$geom)[1], "")
  expect_false("GeomPoint" %in% layers)
})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG

bayesAppInputs <- list(
  timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "1440",
  plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 50, ageUnit = "1",
  sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
  bayesPKVariability = 25, bayesResidualVariability = 5
)

test_that("the sidebar's measurements update the drug in the app", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesAppInputs)
    dt <- doseTableInit
    dt[1:4, ] <- list("vancomycin", c("0", "60", "720", "780"), c("1000", "0", "1000", "0"), "mg/hr")
    dt[5:6, ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_null(drugs()$vancomycin$bayesian)
    expect_match(as.character(output$bayesTableUI$html), "Measured concentrations")

    session$setInputs(bayesTable = list(
      rows = list(list("vancomycin", "690", "9"), list("vancomycin", "780", "32"),
                  list("", "", "")),
      tag = "minutes/relative", seq = 1))
    session$elapse(2000)
    fit <- bayesUpdate()$fits$vancomycin
    expect_equal(fit$observations$Time, c(690, 780))
    expect_equal(drugs()$vancomycin$bayesian$clearance, fit$clearance)
    expect_true("vancomycin (population)" %in% names(drugs()))
    expect_match(as.character(output$bayesSummary$html), "vancomycin: clearance x")
    expect_equal(bayesPoints()$Concentration, c(9, 32))
    # The volume's slider reaches the fit, the clearance's keeping its own
    expect_equal(fit$key$omega, c(bayesianSD(25), bayesianSD(BAYES_VOLUME_VARIABILITY_DEFAULT)))
    session$setInputs(bayesVolumeVariability = 80)
    session$elapse(2000)
    expect_equal(bayesUpdate()$fits$vancomycin$key$omega, c(bayesianSD(25), bayesianSD(80)))

    # A forged drug or a cut table changes nothing it should not
    session$setInputs(bayesTable = list(rows = list(list("nonsense", "690", "9")),
                                        tag = "minutes/relative", seq = 2))
    session$elapse(2000)
    expect_null(drugs()$vancomycin$bayesian)
    expect_match(paste(bayesUpdate()$problems, collapse = " "), "nonsense is not in the dose table")

    session$setInputs(bayesClear = 1)
    session$elapse(2000)
    expect_equal(nrow(bayes$observations()), 0)
    # A new patient (a teaching scenario's load) puts every variability back,
    # the volume's included
    # with_mocked_bindings(), not local_mocked_bindings(): testServer()'s frame
    # never exits, so a local mock stayed in the namespace for every later
    # test file (updateSliderInput sent nothing in 23 tests under R CMD check)
    sent <- list()
    with_mocked_bindings(
      bayes$clear(),
      updateSliderInput = function(session, inputId, value = NULL, ...) {
        sent[[inputId]] <<- value
      })
    expect_equal(sent$bayesVolumeVariability, BAYES_VOLUME_VARIABILITY_DEFAULT)
    expect_equal(sent$bayesPKVariability, BAYES_PK_VARIABILITY_DEFAULT)
    expect_false("vancomycin (population)" %in% names(drugs()))
  })
})

.sprglobals$config <- oldConfig

# --- Teaching scenarios that carry measurements (R/help-scenarios.R) ---------

test_that("a scenario's measurements are checked against its doses and its plot", {
  s <- helpScenarioById("warfarin-bayesian-inr")
  expect_length(helpScenarioCheck(s), 0)
  expect_equal(nrow(s$measurements), 4)
  bad <- s
  bad$measurements <- helpMeasurements(c("fentanyl", 1440, 1))
  expect_match(helpScenarioCheck(bad), "does not dose: fentanyl", all = FALSE)
  bad$measurements <- helpMeasurements(c("warfarin", 0, 1.2))
  expect_match(helpScenarioCheck(bad), "not after its first dose", all = FALSE)
  bad$measurements <- helpMeasurements(c("warfarin", 30 * MINS_PER_DAY, 1.2))
  expect_match(helpScenarioCheck(bad), "beyond Max time", all = FALSE)
  bad$measurements <- helpMeasurements(c("warfarin", 1440, 0))
  expect_match(helpScenarioCheck(bad), "invalid measured concentration", all = FALSE)
  bad <- s
  bad$options$bayesResidualVariability <- 0
  expect_match(helpScenarioCheck(bad), "bayesResidualVariability out of range", all = FALSE)
  # a value the slider cannot show, which the browser would snap while the
  # scenario's page printed it (review of PR #729)
  bad <- s
  bad$options$bayesPKVariability <- 27
  expect_match(helpScenarioCheck(bad), "bayesPKVariability .*slider's step", all = FALSE)
  bad <- s
  bad$options$bayesVolumeVariability <- 27
  expect_match(helpScenarioCheck(bad), "bayesVolumeVariability .*slider's step", all = FALSE)
  bad <- s
  bad$options$bayesResidualVariability <- 5.5
  expect_match(helpScenarioCheck(bad), "bayesResidualVariability .*slider's step", all = FALSE)
  ok <- s
  ok$options$bayesPKVariability <- 40
  ok$options$bayesVolumeVariability <- 90
  ok$options$bayesResidualVariability <- 12
  expect_length(helpScenarioCheck(ok), 0)
  # every scenario carries a table (empty when it has no measurements) and
  # variabilities the sliders can show
  for (other in helpScenarios()) {
    expect_true(is.data.frame(other$measurements), info = other$id)
    expect_false(any(grepl("Variability", helpScenarioCheck(other))), info = other$id)
  }
})

test_that("a scenario's measurement must be of a drug the panel offers, after a dose above 0", {
  s <- helpScenarioById("warfarin-bayesian-inr")
  # a dose of 0 is no dose: the first dose is the first above 0, as the
  # update counts it (bayesianUpdateDrugs())
  s$doses <- data.frame(Drug = c("vancomycin", "vancomycin"), Time = c(0, 60),
                        Dose = c(0, 1000), Units = c("mg", "mg"), stringsAsFactors = FALSE)
  s$options$timeUnits <- "minutes"
  s$options$maximum <- 720
  s$measurements <- helpMeasurements(c("vancomycin", 30, 20))
  expect_match(helpScenarioCheck(s), "not after its first dose above 0", all = FALSE)
  s$measurements <- helpMeasurements(c("vancomycin", 90, 20))
  expect_false(any(grepl("vancomycin", helpScenarioCheck(s))))
  s$doses$Dose <- c(0, 0)
  expect_match(helpScenarioCheck(s), "never given a dose above 0", all = FALSE)
  # the panel leaves the inhaled agents out of its Drug list
  gas <- Find(function(x) any(isGasDrug(x$doses$Drug)), helpScenarios())
  agent <- gas$doses$Drug[isGasDrug(gas$doses$Drug)][1]
  gas$measurements <- helpMeasurements(c(agent, 10, 1))
  expect_match(helpScenarioCheck(gas), "inhaled agent", all = FALSE)
})

test_that("a scenario's measurements are converted to the units the Drug Library shows", {
  s <- helpScenarioById("tci-propofol")
  s$measurements <- helpMeasurements(c("propofol", 30, 2.5))
  expect_length(helpScenarioCheck(s), 0)
  dd <- getDrugDefaultsGlobal()
  dd$Concentration.Units[dd$Drug == "propofol"] <- "ng"
  out <- helpScenarioInSessionUnits(s, dd)
  expect_equal(out$measurements$Concentration, 2500)
  expect_identical(out$converted, "propofol")
  # in the library's own units nothing changes
  expect_identical(helpScenarioInSessionUnits(s, getDrugDefaultsGlobal())$measurements,
                   s$measurements)
  # a level a conversion would take past the table's ceiling refuses the load
  s$measurements$Concentration <- MAX_DOSE_VALUE / 10
  expect_null(helpScenarioInSessionUnits(s, dd))
  # and a drug measured but not given by TCI is converted too
  s <- helpScenarioById("warfarin-bayesian-inr")
  s$doses <- data.frame(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg",
                        stringsAsFactors = FALSE)
  s$measurements <- helpMeasurements(c("vancomycin", 1440, 20))
  dd <- getDrugDefaultsGlobal()
  from <- dd$Concentration.Units[dd$Drug == "vancomycin"]
  dd$Concentration.Units[dd$Drug == "vancomycin"] <- setdiff(c("mcg", "ng"), from)
  expect_equal(helpScenarioInSessionUnits(s, dd)$measurements$Concentration,
               20 * mcgPerMlScale(from) / mcgPerMlScale(setdiff(c("mcg", "ng"), from)))
})

test_that("loading a scenario sets the sliders to its own variabilities", {
  sent <- list()
  local_mocked_bindings(updateSliderInput = function(session, inputId, value = NULL, ...) {
    sent[[inputId]] <<- value
  })
  session <- shiny::MockShinySession$new()
  s <- helpScenarioById("warfarin-bayesian-inr")
  s$options$bayesPKVariability <- 40
  s$options$bayesVolumeVariability <- 90
  s$options$bayesResidualVariability <- 12
  applyHelpScenario(session, s, shiny::reactiveVal(doseTableInit),
                    shiny::reactiveVal(eventTableInit))
  expect_equal(sent$bayesPKVariability, 40)
  expect_equal(sent$bayesVolumeVariability, 90)
  expect_equal(sent$bayesResidualVariability, 12)
  # and a scenario that sets none of them leaves no slider where the last
  # session put it
  sent <- list()
  applyHelpScenario(session, helpScenarioById("warfarin-bayesian-inr"),
                    shiny::reactiveVal(doseTableInit), shiny::reactiveVal(eventTableInit))
  expect_equal(sent$bayesVolumeVariability, BAYES_VOLUME_VARIABILITY_DEFAULT)
})

test_that("loading a scenario puts its measurements in the table, or clears it", {
  session <- shiny::MockShinySession$new()
  doseTable <- shiny::reactiveVal(doseTableInit)
  eventTable <- shiny::reactiveVal(eventTableInit)
  got <- NULL
  restore <- function(measurements, format) got <<- list(m = measurements, format = format)
  s <- helpScenarioById("warfarin-bayesian-inr")
  applyHelpScenario(session, s, doseTable, eventTable, restoreMeasurements = restore)
  expect_identical(got$m, s$measurements)
  expect_equal(got$format, timeFormat("days", "relative"))
  # a scenario without measurements clears what the previous session had
  applyHelpScenario(session, helpScenarioById("propofol-bolus"), doseTable, eventTable,
                    restoreMeasurements = restore)
  expect_equal(nrow(got$m), 0)
  # and the page lists them, with the two variabilities
  html <- helpScenarioPageHTML("warfarin-bayesian-inr")
  expect_match(html, "Measured concentrations (Bayesian Updating)", fixed = TRUE)
  expect_match(html, "1.3 INR", fixed = TRUE)
  expect_match(html, "Within-patient variability", fixed = TRUE)
  expect_false(grepl("Within-patient variability", helpScenarioPageHTML("propofol-bolus"), fixed = TRUE))
})

test_that("a ?scenario= link with measurements fills the Bayesian table as the session starts", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  withr::defer(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("warfarin-bayesian-inr")
  local_mocked_bindings(deepLinkFromQuery = function(...) list(scenario = s, help = NULL, problems = character(0)))
  shiny::testServer(app_server, {
    expect_false(startupMenuOpen)
    stored <- bayes$rows()
    expect_equal(stored$rows$Time, c("3", "5", "7", "10"))
    expect_equal(stored$rows$Concentration, c("1.3", "1.6", "1.9", "2.2"))
    expect_equal(stored$format, timeFormat("days", "relative"))
  })
})

test_that("the voriconazole trough-fit teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/voriconazole-trough-bayesian.md quotes these, so a
  # change to the model or the update that moves them fails here before the
  # page is wrong.  Voriconazole is saturable (Michaelis-Menten), so Suggest a
  # schedule is not offered: this is a Bayesian trough-fit scenario, tested as
  # warfarin-bayesian-inr is, not a schedule scenario.
  s <- helpScenarioById("voriconazole-trough-bayesian")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  DT <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                   Units = s$doses$Units, stringsAsFactors = FALSE)
  prior <- recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = p$age, weight = p$weight,
                         height = p$height, sex = p$sex, cyp2c19 = p$cyp2c19)
  rebuild <- function(drug, individual)
    recalculatePK(NULL, getDrugDefaultsGlobal(), DT[DT$Drug == drug, , drop = FALSE],
                  age = p$age, weight = p$weight, height = p$height, sex = p$sex,
                  cyp2c19 = p$cyp2c19, individual = individual)[[drug]]
  res <- bayesianUpdateDrugs(prior, DT, noEvents, s$measurements, rebuild = rebuild)
  fit <- res$fits$voriconazole
  expect_true(fit$converged)
  # the clearance (and essentially unchanged volume) the panel shows
  expect_equal(c(fit$clearance, fit$volume), c(0.559, 1.000), tolerance = 0.01)

  # the day-7 trough (10080 min reads as the pre-dose trough), population and
  # individualized, at a given CYP2C19 phenotype
  trough <- function(cyp2c19 = p$cyp2c19, individual = NULL) {
    t <- 7 * MINS_PER_DAY
    drugs <- recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = p$age, weight = p$weight,
                           height = p$height, sex = p$sex, cyp2c19 = cyp2c19,
                           individual = if (!is.null(individual)) list(voriconazole = individual))
    out <- withOutputTimes(t, processdoseTable(DT, noEvents, drugs, t + 1, FALSE))
    w <- out$voriconazole$wide
    w$Plasma[match(t, w$Time)]
  }
  # population below the 2 mg/L floor, individualized in the 2-6 band
  expect_equal(trough(), 1.18, tolerance = 0.02)
  expect_equal(trough(individual = list(clearance = fit$clearance, volume = fit$volume)),
               2.34, tolerance = 0.03)
  # the "Try next" figure: a normal metaboliser is predicted far below target
  expect_equal(trough(cyp2c19 = CYP2C19_NORMAL), 0.25, tolerance = 0.02)
})

test_that("the warfarin rising-INR teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/warfarin-rising-inr.md quotes these, so a change
  # to the model or the update that moves them fails here before the page is
  # wrong.  An INR is not in proportion to the dose, so Suggest a schedule is
  # not offered and the page has the user try a dose by hand: this is a
  # Bayesian scenario, tested as warfarin-bayesian-inr is.
  s <- helpScenarioById("warfarin-rising-inr")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  expect_identical(c(p$cyp2c9, p$vkorc1), c("*1/*1", "GA"))
  DT <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                   Units = s$doses$Units, stringsAsFactors = FALSE)
  build <- function(doses, vkorc1 = p$vkorc1, individual = NULL)
    recalculatePK(NULL, getDrugDefaultsGlobal(), doses, age = p$age, weight = p$weight,
                  height = p$height, sex = p$sex, cyp2c9 = p$cyp2c9, vkorc1 = vkorc1,
                  individual = individual)
  # the plotted INR at `days`, for the model or a fitted patient
  inr <- function(doses, days, individual = NULL, vkorc1 = p$vkorc1, maximum = s$options$maximum) {
    t <- days * MINS_PER_DAY
    drugs <- build(doses, vkorc1, if (!is.null(individual)) list(warfarin = individual))
    w <- withOutputTimes(t, processdoseTable(doses, noEvents, drugs, maximum, FALSE))$warfarin$wide
    w$Plasma[match(t, w$Time)]
  }
  fitted <- function(levels = s$measurements, vkorc1 = p$vkorc1, ...) {
    res <- bayesianUpdateDrugs(
      build(DT, vkorc1), DT, noEvents, levels, maximum = s$options$maximum,
      rebuild = function(drug, individual)
        build(DT[DT$Drug == drug, , drop = FALSE], vkorc1, individual)[[drug]], ...)
    fit <- res$fits$warfarin
    expect_true(fit$converged)
    list(clearance = fit$clearance, volume = fit$volume)
  }
  days <- s$measurements$Time / MINS_PER_DAY
  expect_equal(days, c(3, 5, 7, 10, 14))
  end <- 28 - 1 / MINS_PER_DAY               # the last minute of the plot
  settled <- 56 - 1 / MINS_PER_DAY
  longer <- 56 * MINS_PER_DAY

  # The model alone: in the target, settling at 2.4
  expect_equal(inr(DT, days), c(1.26, 1.57, 1.84, 2.11, 2.28), tolerance = 0.005)
  expect_equal(inr(DT, end), 2.39, tolerance = 0.005)

  # The INRs are the source model's own for a patient on amiodarone (its
  # covariate: S-warfarin clearance x0.760, R-warfarin x0.872), rounded to
  # one decimal.  That patient settles at 3.7.
  original <- warfarin
  withAmiodarone <- original
  body(withAmiodarone) <- bquote({
    args <- as.list(environment())
    args[["amiodarone"]] <- TRUE
    do.call(.(original), args)
  })
  onAmiodarone <- function(doses, at, maximum = s$options$maximum) {
    local_mocked_bindings(warfarin = withAmiodarone)
    inr(doses, at, maximum = maximum)
  }
  expect_equal(round(onAmiodarone(DT, days), 1), s$measurements$Concentration)
  expect_equal(onAmiodarone(DT, end), 3.64, tolerance = 0.005)
  expect_equal(onAmiodarone(DT, settled, maximum = longer), 3.68, tolerance = 0.005)

  # The update: a slower clearance, heading above the target
  fit <- fitted()
  expect_equal(c(fit$clearance, fit$volume), c(0.789, 0.943), tolerance = 0.01)
  expect_equal(inr(DT, c(14, end), fit), c(2.97, 3.22), tolerance = 0.005)
  # with the first four INRs it already reaches the top of the target
  four <- fitted(s$measurements[1:4, ])
  expect_equal(four$clearance, 0.835, tolerance = 0.01)
  expect_equal(inr(DT, end, four), 2.99, tolerance = 0.005)

  # No schedule for an INR: the dose is tried by hand
  expect_match(tdmScheduleDrugProblem("warfarin", build(DT)$warfarin),
               "the INR is not in proportion to the dose", fixed = TRUE)
  lower <- function(dose) rbind(DT, data.frame(Drug = "warfarin", Time = 14 * MINS_PER_DAY,
                                               Dose = dose, Units = "mg PO qd"))
  # 4 mg from day 14: back in the target, for the fitted patient and for the
  # source model's patient on amiodarone
  expect_equal(inr(lower(4), c(21, end), fit), c(2.59, 2.48), tolerance = 0.005)
  expect_equal(inr(lower(4), settled, fit, maximum = longer), 2.44, tolerance = 0.005)
  expect_equal(onAmiodarone(lower(4), settled, maximum = longer), 2.71, tolerance = 0.005)
  # 3 mg: too large a cut
  expect_equal(inr(lower(3), c(21, end), fit), c(2.08, 1.87), tolerance = 0.005)

  # Try next: each INR counting for more; and the most sensitive genotype,
  # against which the same INRs read as a faster clearance
  tighter <- fitted(residualVariability = 10)
  expect_equal(tighter$clearance, 0.751, tolerance = 0.01)
  expect_equal(inr(DT, end, tighter), 3.44, tolerance = 0.005)
  expect_true(all(inr(DT, days, vkorc1 = "AA") > s$measurements$Concentration))
  expect_equal(inr(DT, end, vkorc1 = "AA"), 4.29, tolerance = 0.005)
  sensitive <- fitted(vkorc1 = "AA")
  expect_equal(sensitive$clearance, 1.185, tolerance = 0.01)
  expect_equal(inr(DT, end, sensitive, vkorc1 = "AA"), 3.32, tolerance = 0.005)
})

test_that("the phenytoin level teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/phenytoin-level-guided.md quotes these.  Phenytoin
  # is saturable (Michaelis-Menten), so Suggest a schedule is not offered and
  # the page has the user try the next dose by hand.
  s <- helpScenarioById("phenytoin-level-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  DT <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                   Units = s$doses$Units, stringsAsFactors = FALSE)
  build <- function(doses, individual = NULL)
    recalculatePK(NULL, getDrugDefaultsGlobal(), doses, age = p$age, weight = p$weight,
                  height = p$height, sex = p$sex, cyp2c9 = p$cyp2c9, individual = individual)
  # the plotted level twelve hours after the dose of each of `days`
  level <- function(doses, days, individual = NULL) {
    t <- (days + 0.5) * MINS_PER_DAY
    drugs <- build(doses, if (!is.null(individual)) list(phenytoin = individual))
    w <- withOutputTimes(t, processdoseTable(doses, noEvents, drugs, s$options$maximum,
                                             FALSE))$phenytoin$wide
    w$Plasma[match(t, w$Time)]
  }
  fitted <- function(...) {
    res <- bayesianUpdateDrugs(
      build(DT), DT, noEvents, s$measurements, maximum = s$options$maximum,
      rebuild = function(drug, individual)
        build(DT[DT$Drug == drug, , drop = FALSE], individual)[[drug]], ...)
    fit <- res$fits$phenytoin
    expect_true(fit$converged)
    list(clearance = fit$clearance, volume = fit$volume)
  }
  # the level is drawn twelve hours after the dose of day 20, below the range
  expect_equal(s$measurements$Time, 20.5 * MINS_PER_DAY)
  expect_equal(s$measurements$Concentration, 8)
  row <- getDrugDefaultsGlobal()
  row <- row[row$Drug == "phenytoin", ]
  expect_equal(c(as.numeric(row$Lower), as.numeric(row$Upper)), c(10, 20))

  # The model: on the range's lower edge.  The update: a larger Vmax, and a
  # level that stays below the range on 300 mg a day
  expect_equal(level(DT, c(20, 90)), c(10.72, 10.83), tolerance = 0.003)
  fit <- fitted()
  expect_equal(c(fit$clearance, fit$volume), c(1.152, 1.006), tolerance = 0.005)
  expect_equal(level(DT, c(20, 90), fit), c(8.30, 8.31), tolerance = 0.003)

  # What the factor is applied to: Vmax, about 520 mg of phenytoin a day in
  # the model's man and about 600 in this patient; a 300 mg extended capsule
  # holds 276 mg of phenytoin (the sodium salt, x0.92)
  mm <- build(DT)$phenytoin$PK$michaelisMenten
  if (is.null(mm)) mm <- getDrugPK("phenytoin", p$weight, p$height, p$age, p$sex)$michaelisMenten
  vmax <- mm$vmax * MINS_PER_DAY
  expect_equal(vmax, 521, tolerance = 0.005)
  expect_equal(vmax * fit$clearance, 600, tolerance = 0.005)
  acid <- mm$saltFactor[["default"]]
  expect_equal(300 * acid, 276, tolerance = 0.002)
  expect_equal(round(100 * c(300, 400) * acid / (vmax * fit$clearance)), c(46, 61))

  # No schedule for saturable elimination: the next dose is tried by hand
  expect_match(tdmScheduleDrugProblem("phenytoin", build(DT)$phenytoin),
               "its elimination saturates", fixed = TRUE)
  raised <- function(dose) rbind(DT, data.frame(Drug = "phenytoin", Time = 28 * MINS_PER_DAY,
                                                Dose = dose, Units = "mg PO ER qd"))
  # 400 mg from day 28: a third more drug, nearly double the level, slowly;
  # and the model's typical patient carried above the range
  four <- level(raised(400), c(35, 42, 56, 90), fit)
  expect_equal(four, c(13.52, 14.65, 15.15, 15.22), tolerance = 0.003)
  expect_gt(four[4] / level(DT, 90, fit), 1.8)
  # nine tenths of the rise from 8.3 takes two weeks
  rise <- (four - 8.31) / (four[4] - 8.31)
  expect_lt(rise[1], 0.9)
  expect_gt(rise[2], 0.9)
  expect_equal(level(raised(400), 90), 22.64, tolerance = 0.003)
  # 500 mg: past 20 within a week, 24 after two, past 30 and still rising
  five <- level(raised(500), c(35, 42, 83, 90), fit)
  expect_equal(five[c(1, 2, 4)], c(20.04, 24.24, 30.51), tolerance = 0.003)
  expect_gt(five[4], five[3])
  expect_gt(five[4] - four[4], 2 * (four[4] - 8.31))
  # 360 mg: inside the range
  expect_equal(level(raised(360), 90, fit), 11.90, tolerance = 0.003)

  # Try next: the level counting for more hardly moves the estimate
  expect_equal(fitted(residualVariability = 5)$clearance, 1.175, tolerance = 0.005)
})

test_that("the search finds the minimum of a sum of squares, within its bounds", {
  # Rosenbrock's valley as residuals: the minimum, 0, at (1, 1)
  fit <- bayesianSearch(function(p) c(10 * (p[2] - p[1]^2), 1 - p[1]),
                        c(-1.2, 1), c(-5, -5), c(5, 5))
  expect_true(fit$converged)
  expect_equal(fit$par, c(1, 1), tolerance = 1e-6)
  # A minimum beyond a bound: held at the bound, the other parameter free
  fit <- bayesianSearch(function(p) c(p[1] - 3, p[2] + 1), c(0, 0), c(-2, -2), c(2, 2))
  expect_true(fit$converged)
  expect_equal(fit$par, c(2, -1), tolerance = 1e-8)
  # Nothing to search from
  expect_false(bayesianSearch(function(p) NULL, c(0, 0), c(-1, -1), c(1, 1))$converged)
})

test_that("a phenytoin fit takes few simulations, to the same estimate", {
  # optim()'s L-BFGS-B, which the search replaced (2026-11-14), took 62
  # simulations to this estimate; each simulates a week of saturable
  # elimination in 2-minute Runge-Kutta steps
  DT <- data.frame(Drug = "phenytoin", Time = 0, Dose = 100, Units = "mg PO tid",
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "phenytoin", Time = c(3, 7) * 1440, Concentration = c(8, 14))
  # The variabilities the estimate was pinned at: the defaults until 2026-12-09
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, pkVariability = 25,
                             residualVariability = 5, rebuild = rebuildFor(DT))
  fit <- res$fits$phenytoin
  expect_true(fit$converged)
  expect_lte(fit$evaluations, 30)
  expect_equal(c(fit$clearance, fit$volume), c(0.6790029, 0.8858258), tolerance = 1e-5)
})

test_that("a TCI drug's patient receives the rates the library's model chose", {
  # The dose table holds the target; the update changes the PK model, not
  # the dose table, so the pump's rates are the library model's (Shafer,
  # 2026-11-14).  Before, the controller ran on each candidate's own model,
  # every prediction was the target itself, and a measurement left the
  # estimate at the model's (factors 1.000 and 1.000).
  DT <- data.frame(Drug = "propofol", Time = 0, Dose = 3, Units = TCI_UNIT_EFFECT,
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "propofol", Time = 60, Concentration = 1.5)
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT),
                             maximum = 120)
  fit <- res$fits$propofol
  expect_equal(fit$observations$Population, 3, tolerance = 1e-3)
  expect_gt(fit$clearance, 1.5)
  # Half the prediction measured: the individual is below the target, but
  # by less than the measurement alone says, the update being shrunk
  # toward the model
  expect_lt(fit$observations$Individual, 2)
  expect_gt(fit$observations$Individual, 1.5)
  out <- processdoseTable(DT, noEvents, res$drugs, 120, FALSE)
  individual <- out$propofol
  population <- out[[bayesianPriorName("propofol")]]
  rates <- function(x) x$tci$rates[, setdiff(names(x$tci$rates), "Drug")]
  expect_equal(rates(individual), rates(population))
  # Every level since the infusion began is below the model's
  w <- individual$wide
  wp <- population$wide
  later <- w$Time > 0
  expect_true(all(w$Plasma[later] < wp$Plasma[match(w$Time[later], wp$Time)]))
})

test_that("the fit is made at normal physiology and the sliders act on the individual", {
  # Shafer, 2026-11-16: the levels describe the patient as they found them,
  # so the sliders are a what-if on the fitted patient (bayesianAtPhysiology())
  DT <- data.frame(Drug = "propofol", Time = c(0, 60), Dose = c(100, 0),
                   Units = "mcg/kg/min", stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "propofol", Time = c(30, 90), Concentration = c(3, 0.8))
  slow <- c(liver = 0.3, renal = 1, cardiac = 0.5, gi = 1)
  build <- function(physiology) function(drug, individual)
    recalculatePK(NULL, getDrugDefaultsGlobal(), DT[DT$Drug == drug, , drop = FALSE],
                  age = patient$age, weight = patient$weight, height = patient$height,
                  sex = patient$sex, individual = individual, physiology = physiology)[[drug]]
  atSliders <- recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = patient$age,
                             weight = patient$weight, height = patient$height,
                             sex = patient$sex, physiology = slow)
  res <- bayesianUpdateDrugs(priorDrugs(DT), DT, noEvents, obs, rebuild = rebuildFor(DT))
  fit <- res$fits$propofol
  drawn <- bayesianAtPhysiology(res$drugs, atSliders, build(slow))
  # The individual, at the sliders
  expected <- build(slow)("propofol", list(propofol = list(clearance = fit$clearance,
                                                            volume = fit$volume)))
  expect_equal(drawn$propofol$PK$default$cl1, expected$PK$default$cl1)
  expect_equal(drawn$propofol$PK$default$v1, expected$PK$default$v1)
  expect_equal(drawn$propofol$bayesian, res$drugs$propofol$bayesian)
  expect_equal(drawn$propofol$Color, res$drugs$propofol$Color)
  # The levels moved the estimate, and the drawn drug is not the population's
  expect_gt(abs(log(fit$clearance)), 0.05)
  expect_false(isTRUE(all.equal(drawn$propofol$PK$default$cl1,
                                atSliders$propofol$PK$default$cl1)))
  # Slower than the individual at normal physiology
  expect_lt(drawn$propofol$PK$default$cl1, res$drugs$propofol$PK$default$cl1)
  # The population line is the model's drug at the sliders
  companion <- drawn[["propofol (population)"]]
  expect_equal(companion$PK$default$cl1, atSliders$propofol$PK$default$cl1)
  expect_equal(companion$companionOf, "propofol")
  expect_equal(companion$Color, res$drugs[["propofol (population)"]]$Color)
  # No estimate, nothing changed
  expect_identical(bayesianAtPhysiology(atSliders, atSliders, build(slow)), atSliders)
})

test_that("the posterior curve reads '(individual)' in the legend beside its population line", {
  # Legend text only: a drug whose "(population)" companion is drawn reads
  # "<drug> (individual)"; one without a companion keeps its plain name, and a
  # companion's own name (population, Minto/Schnider) is untouched (Steven L.
  # Shafer, 2026-12-16).  bayesianLegendLabels() keys off the drawn series, so
  # it relabels only where the population line is actually on the plot.
  drawnFactors <- c("warfarin", "warfarin (population)", "amiodarone",
                    "propofol", "propofol (Schnider)")
  expect_equal(
    bayesianLegendLabels(drawnFactors, drawnFactors),
    c("warfarin (individual)", "warfarin (population)", "amiodarone",
      "propofol", "propofol (Schnider)"))
  # With no population companion drawn, nothing is relabelled
  expect_equal(bayesianLegendLabels(c("amiodarone", "warfarin"), c("amiodarone", "warfarin")),
               c("amiodarone", "warfarin"))
})
