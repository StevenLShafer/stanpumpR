# The osmolar gap (R/osmolarGap.R): a measured level of an osmotic agent
# (mannitol) is its osmolar gap, fitted against the plasma mannitol under the
# plotted serum osmolality, with the patient's own gap estimated beside the
# clearance and the volume, and drawn on a panel of its own.  Drafted by
# Claude Code, 2026-12-26, at the request of Steven L. Shafer ("Build gap
# monitoring").

local_mocked_bindings(outputComments = function(...) {})

gapPatient <- list(age = 35, weight = 70, height = 170, sex = "male")
gapNoEvents <- data.frame(Time = numeric(0), Event = character(0))
gapOsmolality <- 290

# 1 g/kg over 20 minutes every 6 hours, for two days
gapStarts <- seq(0, 2 * 1440 - 1, by = 360)
gapDuration <- 20
gapDT <- function(starts = gapStarts, gkg = 1) {
  data.frame(Drug = "mannitol", Time = as.vector(rbind(starts, starts + gapDuration)),
             Dose = rep(c(gkg * 60 / gapDuration, 0), length(starts)), Units = "g/kg/hr",
             stringsAsFactors = FALSE)
}
gapPriors <- function(DT) {
  recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = gapPatient$age,
                weight = gapPatient$weight, height = gapPatient$height, sex = gapPatient$sex,
                osmolality = gapOsmolality)
}
gapRebuild <- function(DT) {
  function(drug, individual) {
    recalculatePK(NULL, getDrugDefaultsGlobal(), DT[DT$Drug == drug, , drop = FALSE],
                  age = gapPatient$age, weight = gapPatient$weight, height = gapPatient$height,
                  sex = gapPatient$sex, osmolality = gapOsmolality, individual = individual)[[drug]]
  }
}
gapFit <- function(obs, DT = gapDT(), ...) {
  suppressMessages(bayesianUpdateDrugs(gapPriors(DT), DT, gapNoEvents, obs, ...,
                                       rebuild = gapRebuild(DT)))
}

# Plasma mannitol, mmol/L, independently of the package's engines: the
# model's set scaled by the two factors as the update scales it (the volume
# factor on every volume and distribution clearance, the clearance factor on
# CL1), each dose a constant rate for its duration, superposed
# (mammillaryReference(), helpers.R).
gapMannitol <- function(times, clearance = 1, volume = 1, starts = gapStarts, gkg = 1) {
  set <- mannitol(gapPatient$weight, gapPatient$height, gapPatient$age, gapPatient$sex)$PK$default
  for (v in c("v1", "v2", "v3", "cl2", "cl3")) set[[v]] <- set[[v]] * volume
  set$cl1 <- set$cl1 * clearance
  rate <- gkg * gapPatient$weight * 1000 / MANNITOL_MW / gapDuration     # mOsm/min
  total <- numeric(length(times))
  for (s0 in starts) {
    after <- times > s0
    total[after] <- total[after] +
      mammillaryReference(set, times[after] - s0, rate = rate, tStop = gapDuration)
  }
  total
}
gapTroughs <- gapStarts + 355

# The plot as the app draws it, and the measured points it drew
gapPlot <- function(drugs, obs, ...) {
  suppressMessages(simulationPlot(drugs, gapNoEvents, getDrugDefaultsGlobal(), getEventDefaults(),
                                  xBreaks = seq(0, 2880, 480), xLabels = seq(0, 48, 8),
                                  plasmaLinetype = "solid", effectsiteLinetype = "blank",
                                  observations = obs, ...))
}
gapPointLayer <- function(plot) {
  layers <- vapply(plot$plotObject$layers, function(l) class(l$geom)[1], "")
  if (!"GeomPoint" %in% layers) return(NULL)
  plot$plotObject$layers[[which(layers == "GeomPoint")[1]]]$data
}

test_that("the constants are the ones the header derives", {
  expect_equal(OSMOLAR_GAP_BASELINE_MEAN, 10)
  expect_equal(OSMOLAR_GAP_BASELINE_SD, 5)
  # sqrt(7.9^2 - 5^2) = 6.1: the scatter of the gap about measured mannitol
  # in Garcia-Morales 2004's Figure 1a, less the baseline's spread
  expect_equal(OSMOLAR_GAP_RESIDUAL_SD, round(sqrt(7.9^2 - OSMOLAR_GAP_BASELINE_SD^2)))
  expect_equal(OSMOLAR_GAP_PER_MMOL, 1)
  # above any gap, below any osmolality
  expect_gt(OSMOLAR_GAP_MAX, 180)
  expect_lt(OSMOLAR_GAP_MAX, MIN_OSMOLALITY + 1)
})

test_that("the residual's standard deviation follows the Within-patient variability slider", {
  expect_equal(osmolarGapSigma(), OSMOLAR_GAP_RESIDUAL_SD)
  expect_equal(osmolarGapSigma(BAYES_RESIDUAL_VARIABILITY_DEFAULT), 6)
  expect_equal(osmolarGapSigma(2 * BAYES_RESIDUAL_VARIABILITY_DEFAULT), 12)
  # and from the log-scale residual the fit is handed
  for (cv in c(5, 23, 50))
    expect_equal(osmolarGapSigmaFromLog(bayesianSD(cv)), osmolarGapSigma(cv))
})

test_that("the residuals are the marginal likelihood of the gaps, the patient's own gap integrated out", {
  set.seed(7)
  y <- c(14, 22, 31, 37, 28)
  cp <- c(0, 9, 16, 22, 11)
  sigma <- 6; m <- OSMOLAR_GAP_BASELINE_MEAN; s <- OSMOLAR_GAP_BASELINE_SD
  # r ~ N(0, sigma^2 I + s^2 11'): the quadratic form by the matrix itself
  r <- y - cp - m
  Sigma <- diag(sigma^2, length(y)) + s^2
  expect_equal(sum(osmolarGapResiduals(y, cp, sigma)^2), drop(t(r) %*% solve(Sigma) %*% r))
  # which is also the least value, over the baseline, of the residuals about
  # it plus the baseline's own prior
  profile <- stats::optimize(function(b) sum((y - cp - b)^2) / sigma^2 + (b - m)^2 / s^2,
                             c(-50, 100), tol = 1e-10)
  expect_equal(sum(osmolarGapResiduals(y, cp, sigma)^2), profile$objective, tolerance = 1e-8)
  # and the estimate of the baseline is where that least value is: the
  # posterior mean, m + s^2 1' Sigma^-1 r
  expect_equal(osmolarGapBaselineEstimate(y, cp, sigma), profile$minimum, tolerance = 1e-6)
  expect_equal(osmolarGapBaselineEstimate(y, cp, sigma),
               m + s^2 * sum(solve(Sigma) %*% r))
  # one gap before any mannitol: shrunk toward the prior by its own error
  expect_equal(osmolarGapBaselineEstimate(16, 0, 6), 10 + 25 / (36 + 25) * 6)
  # none: the prior's mean
  expect_equal(osmolarGapBaselineEstimate(numeric(0), numeric(0), 6), 10)
  # other priors are taken
  expect_equal(osmolarGapBaselineEstimate(16, 0, 6, mean = 0, sd = 1e6), 16, tolerance = 1e-6)
})

test_that("the plotted osmolality gives back the plasma mannitol", {
  DT <- gapDT()
  times <- c(0, 10, 20, 30, 120, 355, 380, 1435, 2875)
  sim <- suppressMessages(withOutputTimes(times, processdoseTable(DT, gapNoEvents, gapPriors(DT), 2880, FALSE)))
  entry <- sim$mannitol
  expect_true(isOsmolarGapDrug(entry))
  wide <- entry$wide
  osmolality <- wide$Plasma[match(times, wide$Time)]
  # the engine's osmolality is baseline + 0.555 x mannitol; mannitol by an
  # independent solution of the model
  expect_equal(osmolarGapConcentration(entry$osmotic, osmolality), gapMannitol(times),
               tolerance = 1e-6)
  # the gap series is the patient's own gap plus that
  series <- osmolarGapSeries(entry, baseline = 14)
  expect_equal(stats::approx(series$Time, series$Y, times)$y, 14 + gapMannitol(times),
               tolerance = 1e-6)
  # the prior's mean without a baseline, and the entry's own where the fit left one
  expect_equal(osmolarGapBaselineOf(entry), OSMOLAR_GAP_BASELINE_MEAN)
  entry$osmolarGapBaseline <- 17.5
  expect_equal(osmolarGapBaselineOf(entry), 17.5)
  # a companion takes its parent's: the baseline is the patient's
  companion <- entry; companion$osmolarGapBaseline <- NULL
  companion$drug <- "mannitol (population)"; companion$companionOf <- "mannitol"
  expect_equal(osmolarGapBaselineOf(companion, list(mannitol = entry, companion)), 17.5)
  # a drug whose level is its concentration has no gap
  propofol <- suppressMessages(recalculatePK(
    NULL, getDrugDefaultsGlobal(),
    data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg"),
    age = 35, weight = 70, height = 170, sex = "male"))$propofol
  expect_false(isOsmolarGapDrug(propofol))
  expect_null(osmolarGapSeries(propofol))
})

test_that("a gap panel's series name maps back to its drug, and nothing else does", {
  expect_equal(osmolarGapName("mannitol"), "mannitol osmolar gap")
  expect_equal(osmolarGapSeriesDrug(c("mannitol osmolar gap", "mannitol", "mannitol TCI",
                                      "mannitol (population) osmolar gap", "propofol V2")),
               c("mannitol", NA, NA, "mannitol (population)", NA))
})

test_that("gaps from a patient who clears mannitol at 40% find that patient", {
  # the truth by the independent solution: clearance x0.4, the patient's own
  # gap 14, a gap before the first dose and eight troughs, no noise
  own <- 14
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs),
                    Concentration = c(own, own + gapMannitol(gapTroughs, clearance = 0.4)))
  res <- gapFit(obs)
  fit <- res$fits$mannitol
  expect_true(fit$converged)
  expect_false(fit$atLimit)
  # every level is used, the one before the first dose included, and no level
  # is said to have been set aside
  expect_equal(fit$observations$Time, obs$Time)
  expect_length(res$problems, 0)
  # shrunk toward the model by the prior, as every MAP estimate is
  expect_gt(fit$clearance, 0.40)
  expect_lt(fit$clearance, 0.50)
  # (to within 12% since 2026-12-26: at the model's higher clearance the
  # troughs are lower and say a little less; the optimum itself is held
  # exactly, below)
  expect_equal(fit$volume, 1, tolerance = 0.12)
  expect_gt(fit$gapBaseline, own)
  expect_lt(fit$gapBaseline, own + 2.5)

  # The same optimum by an independent route: the model by
  # mammillaryReference(), the likelihood by the full covariance matrix, the
  # search by optim()
  omega <- c(bayesianSD(BAYES_PK_VARIABILITY_DEFAULT), bayesianSD(BAYES_VOLUME_VARIABILITY_DEFAULT))
  sigma <- OSMOLAR_GAP_RESIDUAL_SD
  Sigma <- diag(sigma^2, nrow(obs)) + OSMOLAR_GAP_BASELINE_SD^2
  SigmaInverse <- solve(Sigma)
  objective <- function(eta) {
    r <- obs$Concentration - gapMannitol(obs$Time, exp(eta[1]), exp(eta[2])) - OSMOLAR_GAP_BASELINE_MEAN
    sum((eta / omega)^2) + drop(t(r) %*% SigmaInverse %*% r)
  }
  best <- stats::optim(c(0, 0), objective, method = "BFGS", control = list(reltol = 1e-14))
  expect_equal(fit$eta, best$par, tolerance = 2e-3)
  expect_equal(fit$objective, best$value, tolerance = 1e-5)
  expect_lt(fit$objective, fit$priorObjective)
  # the patient's own gap is its posterior mean at that optimum
  r <- obs$Concentration - gapMannitol(obs$Time, fit$clearance, fit$volume) - OSMOLAR_GAP_BASELINE_MEAN
  expect_equal(fit$gapBaseline,
               OSMOLAR_GAP_BASELINE_MEAN + OSMOLAR_GAP_BASELINE_SD^2 * sum(SigmaInverse %*% r),
               tolerance = 1e-4)
  # what is reported beside each level is the gap, each line from the
  # patient's own gap
  expect_equal(fit$observations$Individual,
               fit$gapBaseline + gapMannitol(obs$Time, fit$clearance, fit$volume), tolerance = 1e-4)
  expect_equal(fit$observations$Population, fit$gapBaseline + gapMannitol(obs$Time),
               tolerance = 1e-4)

  # the drug is updated, with the patient's own gap on it and the model's
  # line beside it
  updated <- res$drugs$mannitol
  expect_equal(updated$bayesian$clearance, fit$clearance)
  expect_equal(updated$osmolarGapBaseline, fit$gapBaseline)
  expect_true("mannitol (population)" %in% names(res$drugs))
  # the summary says what the levels were read as
  expect_match(bayesianFitSummary("mannitol", fit), "Read as the osmolar gap")
  expect_match(bayesianFitSummary("mannitol", fit), "own gap without mannitol is estimated at")
})

test_that("a patient who clears as the model does is fitted as the model", {
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs),
                    Concentration = c(10, 10 + gapMannitol(gapTroughs)))
  fit <- gapFit(obs)$fits$mannitol
  expect_equal(fit$clearance, 1, tolerance = 1e-3)
  expect_equal(fit$volume, 1, tolerance = 1e-3)
  expect_equal(fit$gapBaseline, 10, tolerance = 1e-3)
})

test_that("the Within-patient variability slider weighs the gaps", {
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs),
                    Concentration = c(14, 14 + gapMannitol(gapTroughs, clearance = 0.4)))
  tight <- gapFit(obs, residualVariability = 10)$fits$mannitol
  default <- gapFit(obs)$fits$mannitol
  loose <- gapFit(obs, residualVariability = 50)$fits$mannitol
  # more weight on the levels as it is lowered: nearer the truth of 0.4
  expect_lt(tight$clearance, default$clearance)
  expect_lt(default$clearance, loose$clearance)
  expect_lt(loose$clearance, 1)
  # and the slider is in the fit's key, so a change of it is a new fit
  expect_false(identical(tight$key$sigma, default$key$sigma))
})

test_that("an osmolality typed where a gap is asked for is set aside and said", {
  # until 2026-12-26 a level of mannitol was read as its osmolality: 298 and
  # 305 mOsm/kg must never be fitted as gaps of 298 and 305
  obs <- data.frame(Drug = "mannitol", Time = gapTroughs[1:2], Concentration = c(298, 305))
  res <- gapFit(obs)
  expect_length(res$fits, 0)
  expect_null(res$drugs$mannitol$bayesian)
  expect_match(paste(res$problems, collapse = " "),
               "mannitol: 2 levels above 200 mOsm/kg are not used")
  expect_match(paste(res$problems, collapse = " "), "osmolar gap")
  # beside a real gap, only the osmolality is set aside
  mixed <- rbind(obs[1, ], data.frame(Drug = "mannitol", Time = gapTroughs[2], Concentration = 25))
  res <- gapFit(mixed)
  expect_equal(res$fits$mannitol$observations$Measured, 25)
  expect_match(paste(res$problems, collapse = " "), "mannitol: 1 level above 200 mOsm/kg is not used")
})

test_that("gaps from before the first dose alone give the patient's own gap and no estimate", {
  obs <- data.frame(Drug = "mannitol", Time = 0, Concentration = 16)
  res <- gapFit(obs)
  expect_length(res$fits, 0)
  expect_null(res$drugs$mannitol$bayesian)
  expect_false("mannitol (population)" %in% names(res$drugs))
  expect_equal(res$drugs$mannitol$osmolarGapBaseline, 10 + 25 / (36 + 25) * 6)
  expect_match(paste(res$problems, collapse = " "), "from before the first dose")
  expect_match(paste(res$problems, collapse = " "), "12.5 mOsm/kg")
})

test_that("a gap entered before any mannitol is given still gives the patient's own gap", {
  # the startup menu's row for a drug is a dose of 0 until one is typed, and
  # a gap from then is exactly the measurement of the patient's own gap; it
  # was refused with "no dose above 0 yet" and the panel drawn at the prior's
  # 10 mOsm/kg (Devin's review of PR 1438)
  DT <- data.frame(Drug = "mannitol", Time = 0, Dose = 0, Units = "g/kg/hr",
                   stringsAsFactors = FALSE)
  obs <- data.frame(Drug = "mannitol", Time = 0, Concentration = 16)
  res <- gapFit(obs, DT = DT)
  expect_length(res$fits, 0)
  expect_null(res$drugs$mannitol$bayesian)
  expect_equal(res$drugs$mannitol$osmolarGapBaseline, 10 + 25 / (36 + 25) * 6)
  said <- paste(res$problems, collapse = " ")
  expect_match(said, "this patient's own osmolar gap without mannitol \\(12.5 mOsm/kg\\)")
  expect_no_match(said, "no dose above 0")
  # an osmolality typed there is still set aside, and gives no gap
  res <- gapFit(data.frame(Drug = "mannitol", Time = 0, Concentration = 290), DT = DT)
  expect_null(res$drugs$mannitol[["osmolarGapBaseline", exact = TRUE]])
  expect_match(paste(res$problems, collapse = " "), "1 level above 200 mOsm/kg is not used")
  # and the panel is drawn with the patient's own gap, flat, the level on it
  drugs <- suppressMessages(processdoseTable(
    DT, gapNoEvents, gapFit(obs, DT = DT)$drugs, 2880, FALSE))
  plot <- gapPlot(drugs, obs)
  gap <- plot$plotResults[plot$plotResults$Drug == "mannitol osmolar gap", ]
  expect_equal(range(gap$Y), rep(10 + 25 / (36 + 25) * 6, 2))
  expect_equal(gapPointLayer(plot)$Concentration, 16)

  # every other drug's levels still wait for a dose above 0
  DT <- data.frame(Drug = "vancomycin", Time = 0, Dose = 0, Units = "mg", stringsAsFactors = FALSE)
  res <- suppressMessages(bayesianUpdateDrugs(
    gapPriors(DT), DT, gapNoEvents,
    data.frame(Drug = "vancomycin", Time = 60, Concentration = 20), rebuild = gapRebuild(DT)))
  expect_match(paste(res$problems, collapse = " "), "vancomycin has no dose above 0 yet")
})

test_that("another drug's level before its first dose is still set aside", {
  DT <- data.frame(Drug = "vancomycin", Time = c(60, 120), Dose = c(1000, 0), Units = "mg/hr",
                   stringsAsFactors = FALSE)
  priors <- recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = 50, weight = 70, height = 170,
                          sex = "male")
  res <- suppressMessages(bayesianUpdateDrugs(
    priors, DT, gapNoEvents,
    data.frame(Drug = "vancomycin", Time = c(30, 600), Concentration = c(5, 12)),
    rebuild = function(drug, individual) recalculatePK(
      NULL, getDrugDefaultsGlobal(), DT, age = 50, weight = 70, height = 170, sex = "male",
      individual = individual)[[drug]]))
  expect_match(paste(res$problems, collapse = " "), "at or before the first dose is not used")
  expect_equal(res$fits$vancomycin$observations$Time, 600)
  expect_null(res$fits$vancomycin$gapBaseline)
  expect_false(grepl("osmolar gap", bayesianFitSummary("vancomycin", res$fits$vancomycin)))
})

test_that("the patient's own gap stays on the drug when the physiology is applied afterwards", {
  DT <- gapDT()
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs),
                    Concentration = c(14, 14 + gapMannitol(gapTroughs, clearance = 0.4)))
  res <- gapFit(obs)
  out <- bayesianAtPhysiology(res$drugs, gapPriors(DT), gapRebuild(DT))
  expect_equal(out$mannitol$osmolarGapBaseline, res$fits$mannitol$gapBaseline)
  expect_equal(out$mannitol$bayesian$clearance, res$fits$mannitol$clearance)
  # and where there was a baseline and no estimate
  only <- gapFit(data.frame(Drug = "mannitol", Time = 0, Concentration = 16))
  out <- bayesianAtPhysiology(only$drugs, gapPriors(DT), gapRebuild(DT))
  expect_equal(out$mannitol$osmolarGapBaseline, 10 + 25 / (36 + 25) * 6)
})

test_that("the levels are drawn on a gap panel under the drug's own, never on its osmolality", {
  DT <- gapDT()
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs),
                    Concentration = c(14, 14 + gapMannitol(gapTroughs, clearance = 0.4)))
  res <- gapFit(obs)
  drugs <- suppressMessages(processdoseTable(DT, gapNoEvents, res$drugs, 2880, FALSE))
  plot <- gapPlot(drugs, obs)
  # the gap panel directly under the drug's own
  expect_equal(levels(plot$plotResults$Wrap),
               c("mannitol\n(mOsm/kg)", "mannitol osmolar gap\n(mOsm/kg)"))
  # its curve is the patient's own gap plus the individual's mannitol
  gap <- plot$plotResults[plot$plotResults$Drug == "mannitol osmolar gap", ]
  fit <- res$fits$mannitol
  at <- c(30, 355, 1435, 2875)
  expect_equal(stats::approx(gap$Time, gap$Y, at)$y,
               fit$gapBaseline + gapMannitol(at, fit$clearance, fit$volume), tolerance = 1e-4)
  # and the model's own line beside it, from the same baseline
  model <- plot$plotResults[plot$plotResults$Drug == "mannitol (population) osmolar gap", ]
  expect_equal(as.character(unique(model$Wrap)), "mannitol osmolar gap\n(mOsm/kg)")
  expect_equal(stats::approx(model$Time, model$Y, at)$y, fit$gapBaseline + gapMannitol(at),
               tolerance = 1e-4)
  # every level is a point on the gap panel, none on the osmolality panel
  points <- gapPointLayer(plot)
  expect_equal(points$Time, obs$Time)
  expect_equal(points$Concentration, obs$Concentration)
  expect_equal(as.character(unique(points$Wrap)), "mannitol osmolar gap\n(mOsm/kg)")
  # the gap's lines are not legend entries of their own
  built <- ggplot2::ggplot_build(plot$plotObject)
  colourBreaks <- built$plot$scales$get_scales("colour")$get_breaks()
  expect_false(any(grepl("osmolar gap", colourBreaks)))
  expect_true("mannitol" %in% colourBreaks)
  # the gap panel runs from zero; the osmolality panel does not
  ranges <- lapply(built$layout$panel_params, function(p) p$y.range)
  expect_gt(ranges[[1]][1], 200)
  expect_lte(ranges[[2]][1], 0)

  # without a level there is no gap panel
  none <- gapPlot(drugs, NULL)
  expect_equal(levels(none$plotResults$Wrap), "mannitol\n(mOsm/kg)")
  # nor under normalization, where no level is drawn either
  normalized <- gapPlot(drugs, obs, normalization = "Peak plasma")
  expect_false(any(grepl("osmolar gap", levels(normalized$plotResults$Wrap))))
  expect_null(gapPointLayer(normalized))
})

test_that("the gap panel sits directly under its drug's own, before the next drug's", {
  # ondansetron follows mannitol in the library, whose order is the plot's
  library <- getDrugDefaultsGlobal()$Drug
  expect_lt(match("mannitol", library), match("ondansetron", library))
  DT <- rbind(gapDT(gapStarts[1:2]),
              data.frame(Drug = "ondansetron", Time = 0, Dose = 4, Units = "mg", stringsAsFactors = FALSE))
  obs <- data.frame(Drug = "mannitol", Time = c(0, 355), Concentration = c(12, 20))
  res <- gapFit(obs, DT)
  drugs <- suppressMessages(processdoseTable(DT, gapNoEvents, res$drugs, 720, FALSE))
  plot <- suppressMessages(simulationPlot(drugs, gapNoEvents, getDrugDefaultsGlobal(), getEventDefaults(),
                                          xBreaks = seq(0, 720, 120), xLabels = seq(0, 12, 2),
                                          plasmaLinetype = "solid", effectsiteLinetype = "blank",
                                          observations = obs))
  expect_equal(sub("\n.*$", "", levels(plot$plotResults$Wrap)),
               c("mannitol", "mannitol osmolar gap", "ondansetron"))
})

test_that("a gap is never drawn against the osmolality, even where its panel cannot be made", {
  DT <- gapDT()
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs[1:2]), Concentration = c(12, 20, 26))
  res <- gapFit(obs)
  drugs <- suppressMessages(processdoseTable(DT, gapNoEvents, res$drugs, 2880, FALSE))
  # no series for the panel: nothing this file knows of does this, which is
  # why it is forced.  The levels must then not be drawn at all: on the
  # drug's own panel a gap of 20 would be a point at 20 on an axis of
  # osmolality, 270 mOsm/kg below the curve
  with_mocked_bindings(osmolarGapSeries = function(...) NULL, {
    plot <- gapPlot(drugs, obs)
    expect_equal(levels(plot$plotResults$Wrap), "mannitol\n(mOsm/kg)")
    expect_null(gapPointLayer(plot))
  })
})

test_that("an osmolality typed as a level is not drawn as a gap either", {
  # the fit sets a level above OSMOLAR_GAP_MAX aside; drawn as a gap of 310
  # it stretched the panel's axis over the real gaps (Devin's review of PR
  # 1438)
  DT <- gapDT()
  real <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs[1:3]), Concentration = c(14, 22, 27, 31))
  typed <- data.frame(Drug = "mannitol", Time = gapTroughs[4], Concentration = 310)
  obs <- rbind(real, typed)
  drugs <- suppressMessages(processdoseTable(DT, gapNoEvents, gapFit(obs)$drugs, 2880, FALSE))
  plot <- gapPlot(drugs, obs)
  points <- gapPointLayer(plot)
  expect_equal(points$Concentration, real$Concentration)
  built <- ggplot2::ggplot_build(plot$plotObject)
  expect_lt(built$layout$panel_params[[2]]$y.range[2], 200)
  # the level at the ceiling itself is a gap
  expect_equal(osmolarGapTooHigh(c(199, 200, 200.1, NA)), c(FALSE, FALSE, TRUE, FALSE))

  # an osmolality alone is no level to draw a panel for
  expect_equal(osmolarGapObservedDrugs(drugs, typed), character(0))
  expect_equal(osmolarGapObservedDrugs(drugs, obs), "mannitol")
  alone <- gapPlot(drugs, typed)
  expect_equal(levels(alone$plotResults$Wrap), "mannitol\n(mOsm/kg)")
  expect_null(gapPointLayer(alone))
})

test_that("outside the United States both panels read mmol/kg and the osmolality panel keeps its floor", {
  DT <- gapDT()
  obs <- data.frame(Drug = "mannitol", Time = c(0, gapTroughs[1:3]), Concentration = c(12, 20, 26, 30))
  res <- gapFit(obs)
  drugs <- suppressMessages(processdoseTable(DT, gapNoEvents, res$drugs, 2880, FALSE))
  plot <- gapPlot(drugs, obs, international = TRUE)
  expect_equal(levels(plot$plotResults$Wrap),
               c("mannitol\n(mmol/kg)", "mannitol osmolar gap\n(mmol/kg)"))
  points <- gapPointLayer(plot)
  expect_equal(points$Concentration, obs$Concentration)
  expect_equal(as.character(unique(points$Wrap)), "mannitol osmolar gap\n(mmol/kg)")
  # the osmolality panel starts just below the baseline, not at zero: found by
  # the drug, the unit's label having been changed by then (until 2026-12-26
  # the panel ran from 0 with the box ticked)
  ranges <- lapply(ggplot2::ggplot_build(plot$plotObject)$layout$panel_params, function(p) p$y.range)
  expect_gt(ranges[[1]][1], 200)
  # and so it does with no level at all
  plain <- gapPlot(drugs, NULL, international = TRUE)
  expect_gt(ggplot2::ggplot_build(plain$plotObject)$layout$panel_params[[1]]$y.range[1], 200)
})

test_that("the panel's units line says a level of mannitol is its osmolar gap", {
  dd <- getDrugDefaultsGlobal()
  expect_equal(bayesUnitsText("mannitol", dd), "mannitol: mOsm/kg, the osmolar gap")
  expect_equal(bayesUnitsText("mannitol", dd, international = TRUE),
               "mannitol: mmol/kg, the osmolar gap")
  # every other drug's line is what it was
  others <- c("vancomycin", "propofol", "warfarin", "heparinCPB")
  expect_equal(bayesUnitsText(others, dd),
               paste0(others, ": ", concentrationUnitText(others, dd)))
})

test_that("Suggest a schedule is not offered for an osmotic agent", {
  DT <- data.frame(Drug = "mannitol", Time = 0, Dose = 0, Units = "g/hr", stringsAsFactors = FALSE)
  drugs <- gapPriors(DT)
  why <- tdmScheduleNonlinear("mannitol", drugs$mannitol)
  expect_match(why, "A schedule for mannitol is not yet offered")
  expect_match(why, "serum osmolality")
  # asked to hold the band it wrote a continuous 29 g/hr, about 700 g a day
  refused <- tryCatch(
    suppressMessages(tdmSchedule(
      "mannitol", drugs, DT, gapNoEvents, start = 0, units = "g/hr", change = "day",
      maintenance = 1440,
      target = list(metric = "curve", value = 310, lower = 300, upper = 320, after = NA_real_),
      reachBy = 360, holdTo = 2880)),
    error = function(e) e)
  expect_s3_class(refused, "tdmScheduleRefused")
  # a drug it does schedule is still offered
  vDT <- data.frame(Drug = "vancomycin", Time = 0, Dose = 0, Units = "mg/hr", stringsAsFactors = FALSE)
  vancomycin <- recalculatePK(NULL, getDrugDefaultsGlobal(), vDT, age = 50, weight = 70,
                              height = 170, sex = "male")$vancomycin
  expect_null(tdmScheduleNonlinear("vancomycin", vancomycin))
})

test_that("the dialog that can offer no drug says why mannitol is not offered", {
  # the general rule alone did not say which part of it mannitol fails
  # (Devin's QA of PR 1438)
  rule <- tdmScheduleNoneText()
  expect_match(rule, "^No drug in the dose table can be given a schedule yet")
  expect_no_match(rule, "mannitol")
  entry <- gapPriors(gapDT())$mannitol
  why <- tdmScheduleDrugProblem("mannitol", entry)
  said <- tdmScheduleNoneText(why)
  expect_true(startsWith(said, rule))
  expect_match(said, "A schedule for mannitol is not yet offered: its plot is the serum osmolality",
               fixed = TRUE)
  # a notification is a few lines: the first reasons, and how many more
  many <- tdmScheduleNoneText(c(why, paste("reason", 1:4), NA, ""))
  expect_match(many, "reason 2", fixed = TRUE)
  expect_no_match(many, "reason 3", fixed = TRUE)
  expect_match(many, "And 2 more drugs.", fixed = TRUE)
  expect_match(tdmScheduleNoneText(c(why, paste("reason", 1:3))), "And 1 more drug.", fixed = TRUE)
  expect_no_match(tdmScheduleNoneText(c(why, why, "reason 1")), "more drug")

  # in the app: mannitol alone, with a level, and Suggest a schedule clicked
  # add = TRUE on the on.exit below is what keeps this mock's own undoing: a
  # plain on.exit() replaces it, and the mock then outlived the test and took
  # the notifications of every test file after this one (43 failures in CI)
  notes <- character(0)
  local_mocked_bindings(showNotification = function(ui, ...) notes <<- c(notes, as.character(ui)))
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "1440",
      plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
      weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 35, ageUnit = "1",
      sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
      osmolality = 290
    )
    dt <- doseTableInit
    dt[1:4, ] <- list("mannitol", c("0", "20", "360", "380"), c("3", "0", "3", "0"), "g/kg/hr")
    dt[5:6, ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1)
    session$flushReact()
    opened <- notes[startsWith(notes, "No drug in the dose table can be given a schedule yet")]
    expect_length(opened, 1)
    expect_match(opened, "A schedule for mannitol is not yet offered", fixed = TRUE)
  })
})

test_that("the TDM API reports a gap beside each level of mannitol", {
  skip_if_not_installed("jsonlite")
  request <- list(
    patient = list(weight = 70, height = 170, age = 35, sex = "male"),
    duration = 24, timeUnit = "hours", output = list(interval = 6),
    doses = list(list(Drug = "mannitol", Time = 0, Dose = 3, Units = "g/kg/hr"),
                 list(Drug = "mannitol", Time = 1 / 3, Dose = 0, Units = "g/kg/hr"),
                 list(Drug = "mannitol", Time = 6, Dose = 3, Units = "g/kg/hr"),
                 list(Drug = "mannitol", Time = 6 + 1 / 3, Dose = 0, Units = "g/kg/hr")),
    levels = list(list(Time = 0, Concentration = 13), list(Time = 5.9, Concentration = 22),
                  list(Time = 11.9, Concentration = 29)))
  out <- suppressMessages(apiTdmFit(apiParseRequest(as.character(
    jsonlite::toJSON(request, auto_unbox = TRUE, digits = NA)))))
  expect_true(out$estimate$updated)
  expect_equal(out$estimate$levelsUsed, 3)
  expect_equal(out$drug$LevelBasis, "osmolar gap, mOsm/kg")
  # the predictions beside the levels are gaps, not osmolalities: the
  # patient's own gap before any mannitol, and within reach of the levels after
  expect_equal(out$levels$Individual[1], out$drug$BaselineGap, tolerance = 1e-6)
  expect_equal(out$levels$Population[1], out$drug$BaselineGap, tolerance = 1e-6)
  expect_true(all(out$levels$Individual < 100))
  expect_true(all(out$levels$Population < 100))
  expect_lt(abs(out$levels$Individual[3] - 29), abs(out$levels$Population[3] - 29))
  # while the curves are the serum osmolality the plot draws
  expect_true(all(out$timeseries$Plasma > 250))
  # a drug whose level is its concentration has neither field
  vancomycin <- list(
    patient = list(weight = 70, height = 170, age = 50, sex = "male"),
    duration = 24, timeUnit = "hours", output = list(interval = 12),
    doses = list(list(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg")),
    levels = list(list(Time = 11.5, Concentration = 14)))
  out <- suppressMessages(apiTdmFit(apiParseRequest(as.character(
    jsonlite::toJSON(vancomycin, auto_unbox = TRUE, digits = NA)))))
  expect_named(out$drug, c("Drug", "ConcentrationUnits"))
})

test_that("in the app a gap typed beside mannitol updates it and draws its panel", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "1440",
      plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
      weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 35, ageUnit = "1",
      sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
      osmolality = 290
    )
    dt <- doseTableInit
    dt[1:4, ] <- list("mannitol", c("0", "20", "360", "380"), c("3", "0", "3", "0"), "g/kg/hr")
    dt[5:6, ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    # the units line says what a level of mannitol is
    expect_match(as.character(output$bayesTableUI$html), "mannitol: mOsm/kg, the osmolar gap")
    expect_equal(levels(plotResultsReactive()$Wrap), "mannitol\n(mOsm/kg)")

    session$setInputs(bayesTable = list(
      rows = list(list("mannitol", "0", "13"), list("mannitol", "355", "24"),
                  list("mannitol", "715", "33"), list("", "", "")),
      tag = "minutes/relative", seq = 1))
    session$elapse(2000)
    fit <- bayesUpdate()$fits$mannitol
    expect_equal(fit$observations$Time, c(0, 355, 715))
    expect_lt(fit$clearance, 1)
    expect_equal(drugs()$mannitol$osmolarGapBaseline, fit$gapBaseline)
    expect_match(as.character(output$bayesSummary$html), "Read as the osmolar gap")
    # the gap panel, under the drug's own
    wraps <- levels(plotResultsReactive()$Wrap)
    expect_equal(wraps, c("mannitol\n(mOsm/kg)", "mannitol osmolar gap\n(mOsm/kg)"))
    # its hover says what the gap is made of
    text <- xy_str(list(x = 355, panelvar1 = "mannitol osmolar gap\n(mOsm/kg)"))
    expect_match(text, "mannitol osmolar gap: ")
    expect_match(text, "this patient's own gap ")
    expect_match(text, "mannitol .* mmol/L")
    # and a click on it is a click on the drug
    expect_equal(imgDrugTime(list(x = 100, panelvar1 = "mannitol osmolar gap\n(mOsm/kg)"))$drug,
                 "mannitol")
  })
})

test_that("the mannitol teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/mannitol-osmolar-gap.md quotes these, so a change
  # to the model or the update that moves them fails here before the page is
  # wrong
  s <- helpScenarioById("mannitol-osmolar-gap")
  expect_length(helpScenarioCheck(s), 0)
  # eight doses of 1 g/kg over 30 minutes, six hours apart, as two rows: the
  # schedule and the 0 in its own unit that stops it at 48 hours
  expect_equal(s$doses$Units, rep("g/kg over 30 min qid", 2))
  expect_equal(s$doses$Time, c(0, 48) * 60)
  expect_equal(s$doses$Dose, c(1, 0))
  given <- expandFiniteInfusions(expandScheduledDoses(
    data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
               Units = s$doses$Units, stringsAsFactors = FALSE), s$options$maximum)$dose)
  expect_equal(given$Time[given$Dose > 0], seq(0, 42, by = 6) * 60)
  expect_true(all(given$Dose[given$Dose > 0] == 2) && all(given$Units == "g/kg/hr"))
  # a gap before the first dose, which the check lets through for mannitol
  # and for nothing else
  expect_equal(s$measurements$Time[1], 0)
  early <- s
  early$doses$Drug <- "vancomycin"; early$doses$Units <- "mg/hr"
  early$measurements$Drug <- "vancomycin"
  expect_match(paste(helpScenarioCheck(early), collapse = " "), "is not after its first dose above 0")
  # an osmolality in a gap's place is refused there too
  wrong <- s
  wrong$measurements$Concentration[2] <- 310
  expect_match(paste(helpScenarioCheck(wrong), collapse = " "), "is not an osmolar gap")
  # the page's table of measurements says what the numbers are
  expect_match(as.character(helpScenarioPageHTML("mannitol-osmolar-gap")), "17 mOsm/kg, the osmolar gap",
               fixed = TRUE)

  p <- s$patient
  DT <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                   Units = s$doses$Units, stringsAsFactors = FALSE)
  run <- function(obs = s$measurements, creatinine = NULL, ...) {
    build <- function(individual = NULL)
      recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = p$age, weight = p$weight,
                    height = p$height, sex = p$sex, osmolality = p$osmolality,
                    creatinine = creatinine, individual = individual)
    res <- suppressMessages(bayesianUpdateDrugs(
      build(), DT, gapNoEvents, obs, ..., rebuild = function(drug, individual) build(individual)[[drug]]))
    at <- c(2875, 4315)
    out <- suppressMessages(withOutputTimes(at, processdoseTable(DT, gapNoEvents, res$drugs, 4320, FALSE)))
    fit <- res$fits$mannitol
    gapAt <- function(e) { g <- osmolarGapSeries(e, fit$gapBaseline); stats::approx(g$Time, g$Y, at)$y }
    osmolalityAt <- function(e) e$wide$Plasma[match(2875, e$wide$Time)]
    list(fit = fit, problems = res$problems, patient = gapAt(out$mannitol),
         model = gapAt(out[["mannitol (population)"]]),
         osmolality = c(osmolalityAt(out$mannitol), osmolalityAt(out[["mannitol (population)"]])),
         entries = res$drugs)
  }
  loaded <- run()
  expect_true(loaded$fit$converged)
  expect_length(loaded$problems, 0)
  # the clearance, the volume and the patient's own gap the panel reports
  expect_equal(c(loaded$fit$clearance, loaded$fit$volume), c(0.410, 1.128), tolerance = 0.01)
  expect_equal(loaded$fit$gapBaseline, 15.6, tolerance = 0.01)
  # the troughs at 48 hours, and a day after the last dose
  expect_equal(loaded$patient, c(41.4, 20.9), tolerance = 0.01)
  expect_equal(loaded$model, c(23.0, 15.7), tolerance = 0.01)
  # the osmolality mannitol alone produces at that trough, on the upper panel
  expect_equal(loaded$osmolality, c(294.3, 284.1), tolerance = 0.001)
  # the terminal half-lives, hours
  halfLife <- function(set) {
    K <- matrix(c(-(set$cl1 + set$cl2 + set$cl3) / set$v1, set$cl2 / set$v2, set$cl3 / set$v3,
                  set$cl2 / set$v1, -set$cl2 / set$v2, 0,
                  set$cl3 / set$v1, 0, -set$cl3 / set$v3), 3, byrow = TRUE)
    log(2) / min(abs(Re(eigen(K)$values))) / 60
  }
  expect_equal(halfLife(loaded$entries$mannitol$PK$default), 10.5, tolerance = 0.01)
  expect_equal(halfLife(loaded$entries[["mannitol (population)"]]$PK$default), 4.2, tolerance = 0.01)

  # Try next: without the gap from before the first dose
  without <- run(obs = s$measurements[-1, ])
  expect_equal(without$fit$clearance, 0.40, tolerance = 0.01)
  expect_equal(without$fit$gapBaseline, 15.05, tolerance = 0.01)
  # with the Within-patient variability at 10%
  expect_equal(run(residualVariability = 10)$fit$clearance, 0.363, tolerance = 0.01)
  # with a serum creatinine of 2.0 mg/dL the model's line rises toward the
  # points and the estimate moves much less
  renal <- run(creatinine = 2)
  expect_equal(renal$fit$clearance, 0.767, tolerance = 0.01)
  expect_equal(renal$model[1], 35.8, tolerance = 0.01)
  expect_equal(renal$patient[1], 43.9, tolerance = 0.01)
})

test_that("these tests leave the app's notification function as they found it", {
  # a mock that outlives its test silences the notifications every later test
  # file reads; this file's dialog test once did
  expect_identical(get("showNotification", envir = environment(app_server)),
                   shiny::showNotification)
})
