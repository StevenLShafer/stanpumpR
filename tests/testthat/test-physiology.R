# The physiology sliders (R/physiology.R): liver function, renal function,
# cardiac output and GI absorption change a drug's parameters through the
# well-stirred model (Wilkinson and Shand 1975; Shafer's chapter 2, Figures
# 10-12), for the drugs with an applied row in physiologyParameters.csv.

# A table with a test row, swapped in for one test and put back after.
withPhysiologyTable <- function(rows, code)
{
  env <- stanpumpR:::.physiologyCache
  old <- env$table
  env$table <- rows
  on.exit(env$table <- old, add = TRUE)
  force(code)
}

testRow <- function(drug, fr, fh, E, firstPass = FALSE)
  data.frame(drug = drug, fraction_renal = fr, fraction_hepatic = fh,
             extraction_ratio = E, oral_first_pass = firstPass,
             verification = "read_full_text", stringsAsFactors = FALSE)

test_that("checkPhysiology fills in normal and refuses what it cannot read", {
  expect_identical(checkPhysiology(NULL), PHYSIOLOGY_DEFAULT)
  expect_identical(checkPhysiology(c(liver = 0.5))[["liver"]], 0.5)
  expect_identical(checkPhysiology(c(liver = 0.5))[["renal"]], 1)
  expect_identical(checkPhysiology(list(cardiac = 2))[["cardiac"]], 2)
  expect_error(checkPhysiology(c(liver = 0.05)), "between")
  expect_error(checkPhysiology(c(liver = 11)), "between")
  expect_error(checkPhysiology(c(spleen = 1)), "named")
  expect_error(checkPhysiology(c(liver = NA_real_)), "between")
  expect_error(checkPhysiology(c(1, 2)), "named")
  expect_true(physiologyIsNormal(NULL))
  expect_false(physiologyIsNormal(c(gi = 2)))
})

test_that("the well-stirred factors follow the chapter's figures", {
  # Figure 10: a flow-limited drug (E near 1) follows hepatic blood flow, a
  # capacity-limited one (E near 0) is nearly indifferent to it.
  expect_equal(hepaticClearanceFactor(0.999, 0.5, 1), 0.5, tolerance = 2e-3)
  expect_equal(hepaticClearanceFactor(0.01, 0.5, 1), 1, tolerance = 1e-2)
  # Figure 11: the reverse for metabolic capacity.
  expect_equal(hepaticClearanceFactor(0.01, 1, 0.5), 0.5, tolerance = 1e-2)
  expect_equal(hepaticClearanceFactor(0.999, 1, 0.5), 1, tolerance = 2e-3)
  # The limits are exact
  expect_equal(hepaticClearanceFactor(1, 0.3, 7), 0.3)
  expect_equal(hepaticClearanceFactor(0, 0.3, 7), 7)
  # No change at normal, for any E
  for (E in c(0, 0.2, 0.5, 0.9, 1))
  {
    expect_equal(hepaticClearanceFactor(E, 1, 1), 1)
    expect_equal(hepaticExtractionAt(E, 1, 1), E)
  }
  # Against the model written out in full: CL = Q CLint / (Q + CLint) at
  # Q = 1.4 L/min (the chapter's), CLint from E.
  Q <- 1.4
  for (E in c(0.1, 0.5, 0.9)) for (q in c(0.2, 3)) for (l in c(0.3, 4))
  {
    clint <- Q * E / (1 - E)
    cl <- function(Q, clint) Q * clint / (Q + clint)
    expect_equal(hepaticClearanceFactor(E, q, l),
                 cl(q * Q, l * clint) / cl(Q, clint))
    expect_equal(hepaticExtractionAt(E, q, l), l * clint / (q * Q + l * clint))
  }
})

test_that("the clearance is split into its renal, hepatic and other shares", {
  row <- list(fraction_renal = 0.3, fraction_hepatic = 0.5, extraction_ratio = 0.4)
  p <- checkPhysiology(c(renal = 0.1))
  expect_equal(physiologyClearanceFactor(row, p), 0.3 * 0.1 + 0.5 + 0.2)
  p <- checkPhysiology(c(liver = 0.5))
  expect_equal(physiologyClearanceFactor(row, p),
               0.3 + 0.5 * hepaticClearanceFactor(0.4, 1, 0.5) + 0.2)
  # Kidneys shut down: only the renal share goes
  p <- checkPhysiology(c(renal = PHYSIOLOGY_MIN))
  expect_equal(physiologyClearanceFactor(row, p), 0.3 * 0.1 + 0.7)
  # The extrahepatic, non-renal share (esterases) is untouched by everything
  row <- list(fraction_renal = 0, fraction_hepatic = 0, extraction_ratio = NA)
  p <- checkPhysiology(c(liver = 0.1, renal = 0.1, cardiac = 0.1))
  expect_identical(physiologyClearanceFactor(row, p), 1)
})

test_that("renal metabolism with an extraction ratio is flow-limited too", {
  row <- list(fraction_renal = 0.27, fraction_hepatic = 0.6, extraction_ratio = 0.87,
              renal_extraction_ratio = 0.58)
  # Renal function alone: well-stirred in r, not linear
  p <- checkPhysiology(c(renal = 0.1))
  expect_equal(physiologyClearanceFactor(row, p),
               0.27 * hepaticClearanceFactor(0.58, 1, 0.1) + 0.6 + 0.13)
  expect_gt(physiologyClearanceFactor(row, p), 0.27 * 0.1 + 0.73)
  # Cardiac output reaches the renal share as well as the hepatic one
  p <- checkPhysiology(c(cardiac = 0.5))
  expect_equal(physiologyClearanceFactor(row, p),
               0.27 * hepaticClearanceFactor(0.58, 0.5, 1) +
                 0.6 * hepaticClearanceFactor(0.87, 0.5, 1) + 0.13)
  # Filtration (no renal extraction ratio) stays linear and indifferent to flow
  row$renal_extraction_ratio <- NA
  expect_equal(physiologyClearanceFactor(row, checkPhysiology(c(renal = 0.1))),
               0.27 * 0.1 + 0.73)
  expect_equal(physiologyClearanceFactor(row, checkPhysiology(c(cardiac = 0.5))),
               0.27 + 0.6 * hepaticClearanceFactor(0.87, 0.5, 1) + 0.13)
})

test_that("first pass follows the extraction ratio and never passes F = 1", {
  row <- list(extraction_ratio = 0.7, oral_first_pass = TRUE)
  p <- checkPhysiology(c(liver = 0.5))
  E2 <- hepaticExtractionAt(0.7, 1, 0.5)
  expect_equal(physiologyFirstPassFactor(row, p), (1 - E2) / 0.3)
  expect_gt(physiologyFirstPassFactor(row, p), 1)
  row$oral_first_pass <- FALSE
  expect_identical(physiologyFirstPassFactor(row, p), 1)
  X <- list(PK = list(default = list(v1 = 1, cl1 = 1, ka_PO = 0.01,
                                     bioavailability_PO = 0.6)))
  out <- applyPhysiology(X, list(fraction_renal = 0, fraction_hepatic = 1,
                                 extraction_ratio = 0.9, oral_first_pass = TRUE),
                         checkPhysiology(c(liver = 0.1)))
  expect_identical(out$PK$default$bioavailability_PO, 1)
})

test_that("applyPhysiology scales what it should and nothing else", {
  X <- list(PK = list(default = list(v1 = 5, v2 = 20, v3 = 100, cl1 = 1, cl2 = 2,
                                     cl3 = 0.5, ka_PO = 0.02,
                                     bioavailability_PO = 0.5, tlag_PO = 3)))
  row <- list(fraction_renal = 0.1, fraction_hepatic = 0.8, extraction_ratio = 0.5,
              oral_first_pass = FALSE)
  p <- checkPhysiology(c(cardiac = 0.5, gi = 3))
  s <- applyPhysiology(X, row, p)$PK$default
  expect_equal(s$v1, 5 * 0.5 ^ PHYSIOLOGY_V1_CARDIAC_EXPONENT)
  expect_identical(s$v2, 20)
  expect_identical(s$v3, 100)
  expect_equal(s$cl1, physiologyClearanceFactor(row, p))
  expect_equal(s$cl2, 2 * 0.5)
  expect_equal(s$cl3, 0.5 * 0.5)
  expect_equal(s$ka_PO, 0.06)
  expect_identical(s$bioavailability_PO, 0.5)
  expect_identical(s$tlag_PO, 3)
})

test_that("the sliders' log10 values become factors", {
  f <- physiologyFromInputs(list(liver = -1, renal = 1, cardiac = log10(0.5), gi = 0.001))
  expect_equal(f[["liver"]], 0.1)
  expect_equal(f[["renal"]], 10)
  expect_equal(f[["cardiac"]], 0.5)
  expect_identical(f[["gi"]], 1)
  expect_identical(physiologyFromInputs(list()), PHYSIOLOGY_DEFAULT)
  expect_equal(physiologyFromInputs(list(liver = -5))[["liver"]], PHYSIOLOGY_MIN)
  expect_identical(physiologySummary(PHYSIOLOGY_DEFAULT), "")
  expect_match(physiologySummary(c(liver = 0.5)), "liver function")
})

test_that("getDrugPK applies a row, scales ke0 with cardiac output and moves tPeak", {
  withPhysiologyTable(testRow("fentanyl", 0.05, 0.95, 0.8), {
    base <- getDrugPK("fentanyl", 70, 170, 40, "male")
    expect_null(base$physiology)
    same <- getDrugPK("fentanyl", 70, 170, 40, "male", physiology = PHYSIOLOGY_DEFAULT)
    expect_identical(same$PK, base$PK)

    low <- getDrugPK("fentanyl", 70, 170, 40, "male",
                     physiology = c(cardiac = 0.5, liver = 0.5))
    b <- base$PK$default
    l <- low$PK$default
    fac <- 0.05 + 0.95 * hepaticClearanceFactor(0.8, 0.5, 0.5)
    expect_equal(l$cl1, b$cl1 * fac)
    expect_equal(l$v1, b$v1 * 0.5)
    expect_equal(l$cl2, b$cl2 * 0.5)
    expect_equal(l$ke0, b$ke0 * 0.5 ^ PHYSIOLOGY_KE0_CARDIAC_EXPONENT, tolerance = 1e-7)
    # Liver function alone leaves the effect site where it was
    liver <- getDrugPK("fentanyl", 70, 170, 40, "male", physiology = c(liver = 0.5))
    expect_equal(liver$PK$default$ke0, b$ke0, tolerance = 1e-7)
    expect_false(isTRUE(all.equal(low$tPeak, base$tPeak)))
    expect_equal(low$physiology$clearance, fac)
    # Its parameters are those of an ordinary model with the changed values
    # (and the effect site held), so the simulation is unchanged code.
    expect_equal(l$k10, l$cl1 / l$v1)
  })
})

test_that("a model that supplies ke0 scales it with cardiac output", {
  withPhysiologyTable(testRow("etomidate", 0, 0.98, 0.5), {
    base <- getDrugPK("etomidate", 70, 170, 40, "male")
    low <- getDrugPK("etomidate", 70, 170, 40, "male", physiology = c(cardiac = 0.25))
    expect_equal(low$PK$default$ke0, base$PK$default$ke0 * 0.25 ^ PHYSIOLOGY_KE0_CARDIAC_EXPONENT,
                 tolerance = 1e-7)
  })
})

test_that("morphine's effect site is not slowed by cardiac output", {
  # Barrier-limited: ke0 = PS / (V lambda), so brain flow drops out
  base <- getDrugPK("morphine", 70, 170, 40, "male")
  low <- getDrugPK("morphine", 70, 170, 40, "male", physiology = c(cardiac = 0.3))
  expect_equal(low$PK$default$ke0, base$PK$default$ke0, tolerance = 1e-7)
  # ...while its clearance and V1 still follow cardiac output
  expect_lt(low$PK$default$cl1, base$PK$default$cl1)
  expect_lt(low$PK$default$v1, base$PK$default$v1)
  # A flow-limited drug's ke0 does fall
  f0 <- getDrugPK("propofol", 70, 170, 40, "male")
  f1 <- getDrugPK("propofol", 70, 170, 40, "male", physiology = c(cardiac = 0.3))
  expect_equal(f1$PK$default$ke0, f0$PK$default$ke0 * 0.3 ^ PHYSIOLOGY_KE0_CARDIAC_EXPONENT,
               tolerance = 1e-7)
})

test_that("a drug without an applied row ignores the sliders", {
  withPhysiologyTable(testRow("fentanyl", 0.05, 0.95, 0.8), {
    base <- getDrugPK("propofol", 70, 170, 40, "male")
    moved <- getDrugPK("propofol", 70, 170, 40, "male",
                       physiology = c(liver = 0.1, cardiac = 0.1, renal = 0.1))
    expect_identical(moved$PK, base$PK)
    expect_null(moved$physiology)
    expect_identical(physiologyUnaffected(c("propofol", "fentanyl")), "propofol")
  })
  pending <- testRow("fentanyl", 0.05, 0.95, 0.8)
  pending$verification <- "pending_verification"
  withPhysiologyTable(pending, {
    expect_null(physiologyRow("fentanyl"))
  })
})

test_that("the simulation responds: a lower clearance leaves more drug", {
  withPhysiologyTable(testRow("fentanyl", 0.05, 0.95, 0.8), {
    dose <- data.frame(Drug = "fentanyl", Time = c(0, 0), Dose = c(100, 2),
                       Units = c("mcg", "mcg/kg/hr"), stringsAsFactors = FALSE)
    ev <- data.frame(Time = numeric(0), Event = character(0), stringsAsFactors = FALSE)
    run <- function(p)
      simulateDrugsWithCovariates(dose, ev, 70, 170, 40, "male", 240, FALSE,
                                  physiology = p)$fentanyl$results
    normal <- run(NULL)
    shock <- run(c(cardiac = 0.3))
    at <- function(r) {
      r <- r[r$Site == "Plasma", ]
      r$Y[which.max(r$Time)]
    }
    expect_gt(at(shock), at(normal))
  })
})

test_that("the physiology table is well formed", {
  tab <- physiologyTable()
  expect_named(tab, c("drug", "fraction_renal", "fraction_hepatic",
                      "extraction_ratio", "blood_plasma_ratio",
                      "extraction_basis", "renal_extraction_ratio",
                      "oral_first_pass", "basis",
                      "source_renal", "source_hepatic", "source_extraction",
                      "ke0_permeability_limited", "verification", "notes"))
  expect_false(anyDuplicated(tab$drug) > 0)
  expect_true(all(tab$verification %in% c(PHYSIOLOGY_APPLIED_VERIFICATION,
                                          "pending_verification")))
  dd <- getDrugDefaultsGlobal()
  expect_true(all(tab$drug %in% dd$Drug))
  applied <- tab[tab$verification %in% PHYSIOLOGY_APPLIED_VERIFICATION, ]
  for (i in seq_len(nrow(applied)))
  {
    r <- applied[i, ]
    info <- r$drug
    expect_true(is_valid_number(r$fraction_renal, 0, 1), info = info)
    expect_true(is_valid_number(r$fraction_hepatic, 0, 1), info = info)
    expect_lte(r$fraction_renal + r$fraction_hepatic, 1 + 1e-9)
    if (r$fraction_hepatic > 0)
      expect_true(is_valid_number(r$extraction_ratio, 0, 1), info = info)
    if (!is.na(r$renal_extraction_ratio))
      expect_true(r$fraction_renal > 0 &&
                    is_valid_number(r$renal_extraction_ratio, 0, 1), info = info)
    expect_true(nzchar(r$source_renal) && nzchar(r$source_hepatic), info = info)
    if (r$fraction_hepatic > 0) expect_true(nzchar(r$source_extraction), info = info)
    if (r$fraction_hepatic > 0)
      expect_true(r$extraction_basis %in% c("measured", "computed"), info = info)
    # A computed extraction ratio is the model's own clearance at the
    # reference man over hepatic blood flow (computedExtractionRatio()), so it
    # cannot drift from the model it describes
    if (isTRUE(r$extraction_basis == "computed"))
    {
      expect_true(is_valid_number(r$blood_plasma_ratio, 0.05, 20), info = info)
      X <- get(r$drug, envir = asNamespace("stanpumpR"))(70, 170, 35, "male")
      expect_equal(r$extraction_ratio,
                   round(computedExtractionRatio(r$fraction_hepatic,
                                                 X$PK[[1]]$cl1,
                                                 r$blood_plasma_ratio), 3),
                   tolerance = 1e-9, info = info)
    }
    # A model whose elimination lives outside the PK set cannot be scaled
    X <- get(r$drug, envir = asNamespace("stanpumpR"))(70, 170, 40, "male")
    expect_false(physiologyUnsupported(X), info = info)
    # A parent the sliders scale needs its metabolite scaled as well, or the
    # metabolite would be formed from a moved clearance and cleared at the
    # population's own -- half a change is worse than none
    met <- X[["metabolite", exact = TRUE]]$name
    if (!is.null(met))
      expect_false(is.null(physiologyRow(met)),
                   info = paste(info, "forms", met, "which needs a row too"))
    # And every drug with a row survives the extremes
    for (v in c(PHYSIOLOGY_MIN, PHYSIOLOGY_MAX))
      expect_no_error(getDrugPK(r$drug, 70, 170, 40, "male",
                                physiology = c(liver = v, renal = v,
                                               cardiac = v, gi = v)))
  }
})

test_that("the ke0 illustration's brain model is the ke0 equation", {
  # A step in arterial concentration: Ce = 1 - exp(-ke0 t), exactly
  times <- seq(0, 20, by = 0.05)
  ce <- effectSiteForArterial(times, rep(1, length(times)), 0.3)
  expect_equal(ce, 1 - exp(-0.3 * times), tolerance = 1e-12)
  # A ramp, exact for a piecewise-linear arterial curve
  ce <- effectSiteForArterial(times, times, 0.3)
  expect_equal(ce, times - (1 - exp(-0.3 * times)) / 0.3, tolerance = 1e-10)
  d <- physiologyKe0Drugs()
  # Calibrated: each drug has its stated ke0 at normal brain flow
  expect_equal(brainKe0(d$PS, d$lambda, 1), d$ke0)
  # Flow-limited: ke0 in proportion to brain flow, whatever the solubility
  for (i in 1:2) expect_equal(brainKe0(d$PS[i], d$lambda[i], 0.3) / d$ke0[i], 0.3, tolerance = 1e-6)
  # Permeability-limited: barely changes
  expect_gt(brainKe0(d$PS[3], d$lambda[3], 0.3) / d$ke0[3], 0.9)
})

test_that("the ke0 rationale renders on the help page", {
  fig <- helpPhysiologyKe0Figure()
  expect_match(fig, "<svg")
  expect_equal(lengths(regmatches(fig, gregexpr("<svg", fig))), 3L)
  expect_false(grepl("<script|on[a-z]+=", fig))
  tab <- helpPhysiologyKe0Table()
  expect_match(tab, "Brain flow")
  expect_match(tab, "CO<sup>0.35</sup>")
  prop <- helpPhysiologyPropofolTable()
  expect_equal(length(strsplit(prop, "\n")[[1]]), 5L)
  page <- helpExpandGenerated(paste(readLines(system.file("app-help", "models", "physiology.md",
                                                           package = "stanpumpR")), collapse = "\n"))
  expect_false(grepl("<!-- generated:", page))
})

# ---- The inhaled anesthetics (Shafer, 2026-11-15) ---------------------------
# The cardiac slider sets the gas engine's cardiac output and its split: the
# brain and heart keep cardiac^0.35 of their flow, in a compartment of their
# own (the effect site), and the rest of the output is shared in proportion.

SEVO_RUN <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"),
                       Time = 0, Dose = c(2, 3, 3, 6))

test_that("gasBodyPhysiology leaves a normal body alone and conserves flow and volume", {
  body <- getGasBody(70)
  expect_identical(gasBodyPhysiology(body, 1), body)
  expect_identical(gasBodyPhysiology(body, NULL), body)
  expect_error(gasBodyPhysiology(body, 0), "Invalid")
  expect_error(gasBodyPhysiology(body, NA_real_), "Invalid")
  share <- PHYSIOLOGY_GAS_PROTECTED_SHARE
  for (c in c(0.1, 0.3, 0.5, 2, 10)) {
    b <- gasBodyPhysiology(body, c)
    expect_equal(b$Q_cardiac, body$Q_cardiac * c)
    expect_equal(sum(gasTissueShares(b)), 1)
    expect_true(all(gasTissueShares(b) >= 0))
    expect_equal(gasStateCount(b), 6L)
    # The brain and heart keep share x c^0.35 of normal output.
    expect_equal(b$f_brain * b$Q_cardiac,
                 share * c^PHYSIOLOGY_KE0_CARDIAC_EXPONENT * body$Q_cardiac)
    # The vessel-rich group's volume is only divided, and the other tissues
    # share what is left in their normal proportions.
    expect_equal(b$V_brain + b$V_vrgRest, body$V_brain)
    expect_equal(b$V_brain, body$V_brain * share / body$f_brain)
    rest <- c(b$f_vrgRest, b$f_muscle, b$f_fat)
    expect_equal(rest / sum(rest),
                 c(body$f_brain - share, body$f_muscle, body$f_fat) /
                   (1 - share))
  }
  # At a tenth of normal most of the output is the heart-brain circuit
  # (0.16 x 0.1^0.35 = 0.0715 of normal output, of 0.1).
  expect_equal(gasBodyPhysiology(body, 0.1)$f_brain, 0.16 * 0.1^0.35 / 0.1)
  expect_gt(gasBodyPhysiology(body, 0.1)$f_brain, 0.7)
})

test_that("the split vessel-rich group fills exactly as the lumped one at normal output", {
  # Both parts have the group's flow per volume, so just off normal the
  # simulation is continuous with the five-state engine.
  sim1 <- simulateGases(SEVO_RUN, maximum = 60)
  simN <- simulateGases(SEVO_RUN, maximum = 60,
                        physiology = c(cardiac = 1 + 1e-9))
  expect_equal(ncol(sim1$state$sevoflurane), 5)
  expect_equal(ncol(simN$state$sevoflurane), 6)
  expect_equal(simN$results$Y, sim1$results$Y, tolerance = 1e-7)
  expect_equal(simN$state$sevoflurane[, 6], simN$state$sevoflurane[, 3],
               tolerance = 1e-7)
  # And at exactly normal nothing changes at all.
  expect_identical(simulateGases(SEVO_RUN, maximum = 60,
                                 physiology = PHYSIOLOGY_DEFAULT)$results,
                   sim1$results)
})

test_that("a low cardiac output makes end-tidal rise faster, most for a soluble agent", {
  at <- function(sim, drug, site, t) {
    r <- sim$results[sim$results$Drug == drug & sim$results$Site == site, ]
    stats::approx(r$Time, r$Y, t)$y
  }
  n2o <- data.frame(Drug = c("nitrousOxide", "oxygen", "ventilation"),
                    Time = 0, Dose = c(4, 2, 6))
  for (run in list(list(SEVO_RUN, "sevoflurane", 2), list(n2o, "nitrousOxide", 66.7))) {
    rise <- vapply(c(0.25, 1, 4), function(c)
      at(simulateGases(run[[1]], maximum = 30, physiology = c(cardiac = c)),
         run[[2]], "Alveolar", 2), numeric(1))
    expect_true(all(diff(rise) < 0))
  }
  # Proportionally, the change in FA/FI at 2 min is larger for sevoflurane
  # (blood:gas 0.65) than for nitrous oxide (0.47) -- the chapter's point.
  ratio <- function(dt, drug, c) {
    at(simulateGases(dt, maximum = 30, physiology = c(cardiac = c)), drug, "Alveolar", 2) /
      at(simulateGases(dt, maximum = 30), drug, "Alveolar", 2)
  }
  expect_gt(ratio(SEVO_RUN, "sevoflurane", 0.25), ratio(n2o, "nitrousOxide", 0.25))
})

test_that("in shock the brain keeps its flow, so it fills from the higher arterial tension", {
  brain <- function(c, t) {
    sim <- simulateGases(SEVO_RUN, maximum = 30, physiology = c(cardiac = c))
    r <- sim$results[sim$results$Drug == "sevoflurane" & sim$results$Site == "Brain", ]
    stats::approx(r$Time, r$Y, t)$y
  }
  # Without the split the 6 L group took the brain's preserved flow and the
  # brain at 2 min fell to a fifth of normal; with it, it stays near normal,
  # a little slower (less drug delivered a minute, as for the ke0 of the
  # intravenous drugs), and later rises above normal.
  expect_gt(brain(0.1, 2), 0.6 * brain(1, 2))
  expect_lt(brain(0.1, 2), brain(1, 2))
  expect_gt(brain(0.1, 30), brain(1, 30))
})

test_that("the washout and the time until threshold use the simulation's own body", {
  sim <- simulateGases(SEVO_RUN, maximum = 30, physiology = c(cardiac = 0.3))
  w <- gasWashout(sim, SEVO_RUN, weight = 70)
  expect_identical(w$body, sim$body)
  expect_equal(dim(w$amplitude$sevoflurane)[2], 6)
  rt <- gasRecoveryTime(w, "sevoflurane", 1)
  expect_true(all(is.finite(rt)))
  expect_true(any(rt > 0))
  # Just off normal, the split washout is the lumped one.
  w1 <- gasWashout(simulateGases(SEVO_RUN, maximum = 30), SEVO_RUN)
  wN <- gasWashout(simulateGases(SEVO_RUN, maximum = 30,
                                 physiology = c(cardiac = 1 + 1e-9)), SEVO_RUN)
  expect_equal(gasRecoveryTime(wN, "sevoflurane", 1),
               gasRecoveryTime(w1, "sevoflurane", 1), tolerance = 1e-5)
  expect_equal(macRecoveryTimeExact(wN, 50), macRecoveryTimeExact(w1, 50),
               tolerance = 1e-5)
})

test_that("the Visualizer draws the whole vessel-rich group, so its agent adds up", {
  DT <- cbind(SEVO_RUN, Units = c("%", "L/min", "L/min", "L/min"))
  sim <- simulateGases(SEVO_RUN, maximum = 30, physiology = c(cardiac = 0.3))
  E <- gasDrugEntries(sim, DT, maximum = 30, age = 50)
  r <- viewerGasRun(E$sevoflurane, 0, 30)
  b <- sim$body
  props <- getGasProperties()
  sevo <- props[props$gas == "sevoflurane", ]
  expect_equal(r$volume$vrg, b$V_brain + b$V_vrgRest)
  expect_equal(r$capacity$vrg, (b$V_brain + b$V_vrgRest) * sevo$tg_brain)
  s <- sim$state$sevoflurane
  whole <- (b$V_brain * s[, 3] + b$V_vrgRest * s[, 6]) / (b$V_brain + b$V_vrgRest)
  expect_equal(r$p$vrg, pmax(0, stats::approx(sim$timeLine, whole, r$t / 60,
                                             rule = 2, ties = "ordered")$y))
})

test_that("the panel note counts a drug the sliders reach through its metabolite (2026-12-23)", {
  # Steven L. Shafer, 2026-12-23, "Fix the panel note": option (b) of the
  # decision in docs/physiology-metabolite-rows.md.  A metabolite-only row
  # moves the metabolite's drawn curve while the parent's stands still, and the
  # panel had called the dosed parent "not changed (no physiology data yet)".
  txt <- function(p, d, ...) gsub("\\s+", " ",
    gsub("<[^>]+>", " ", paste(as.character(physiologyNote(p, d, ...)), collapse = " ")))
  liver <- replace(PHYSIOLOGY_DEFAULT, "liver", 0.5)
  renal <- replace(PHYSIOLOGY_DEFAULT, "renal", 0.5)

  # The four pairs that qualify today.  Two predate the metabolite-only rows:
  # codeine has formed morphine, and morphine has had a row, since the panel
  # was built, so this was live long before PR 1366.
  expect_equal(sort(names(physiologyMetaboliteRows(
                 c("codeine", "hydrocodone", "oseltamivir", "tenofovirAlafenamide")))),
               sort(c("codeine", "hydrocodone", "oseltamivir", "tenofovirAlafenamide")))
  expect_equal(unname(physiologyMetaboliteRows("codeine")), "morphine")
  expect_equal(unname(physiologyMetaboliteRows("oseltamivir")), "oseltamivirCarboxylate")

  # The note names the parent AND its metabolite, and no longer calls it
  # "no physiology data yet"
  note <- txt(liver, c("codeine", "hydrocodone"))
  expect_match(note, "Changed through its metabolite: codeine (morphine), hydrocodone (hydromorphone)",
               fixed = TRUE)
  expect_false(grepl("no physiology data", note))
  expect_false(grepl("Changed: ", note, fixed = TRUE))

  # And that it is the metabolite that moves, which is why the line exists
  for (m in c("morphine", "hydromorphone"))
  {
    a <- getDrugPK(m, 70, 170, 40, "male")$PK[[1]]$cl1
    b <- getDrugPK(m, 70, 170, 40, "male", physiology = liver)$PK[[1]]$cl1
    expect_lt(b, a)
  }
  expect_equal(getDrugPK("codeine", 70, 170, 40, "male", physiology = liver)$PK[[1]]$cl1,
               getDrugPK("codeine", 70, 170, 40, "male")$PK[[1]]$cl1)

  # A drug with genuinely no data keeps its own line
  mixed <- txt(liver, c("codeine", "ketorolac"))
  expect_match(mixed, "Changed through its metabolite: codeine (morphine)", fixed = TRUE)
  expect_match(mixed, "Not changed (no physiology data yet): ketorolac", fixed = TRUE)

  # A parent that has a row of its own is still simply "Changed": the line is
  # for a parent WITHOUT one, and PR 1357's invariant means a scaled parent's
  # metabolite has a row anyway
  own <- txt(liver, c("amiodarone", "fluoxetine"))
  expect_match(own, "Changed: amiodarone, fluoxetine", fixed = TRUE)
  expect_false(grepl("through its metabolite", own))
  expect_equal(length(physiologyMetaboliteRows(c("amiodarone", "fluoxetine"))), 0L)

  # Normal physiology still says nothing at all
  expect_null(physiologyNote(PHYSIOLOGY_DEFAULT, c("codeine", "oseltamivir")))
  expect_equal(length(physiologyMetaboliteRows("propofol")), 0L)

  # Body temperature alone reaches it, the metabolite's clearance taking
  # physiologyTemperatureFactor()
  expect_match(txt(PHYSIOLOGY_DEFAULT, "codeine", temperature = 32),
               "Changed through its metabolite: codeine (morphine)", fixed = TRUE)

  # A dosed metabolite answers for itself as well, which is not a contradiction
  both <- txt(liver, c("codeine", "morphine"))
  expect_match(both, "Changed: morphine", fixed = TRUE)
  expect_match(both, "Changed through its metabolite: codeine (morphine)", fixed = TRUE)

  # In the dose table's order, as the "Changed" line is, not the map's
  expect_equal(names(physiologyMetaboliteRows(c("oseltamivir", "tenofovirAlafenamide"))),
               c("oseltamivir", "tenofovirAlafenamide"))
  expect_equal(names(physiologyMetaboliteRows(c("tenofovirAlafenamide", "oseltamivir"))),
               c("tenofovirAlafenamide", "oseltamivir"))

  # A model-group candidate is never dosed, so it never reaches the line
  expect_equal(length(physiologyMetaboliteRows("doxorubicinJoerger")), 0L)
})

test_that("a metabolite the events hold at normal is left off the line (PR 1382 review)", {
  # Devin's review of PR 1382: with a physiology event AFTER time 0 the event
  # engine cannot switch a metabolite-forming parent, so recalculatePK() holds
  # that parent at normal physiology and the metabolite is drawn as what the
  # held parent formed -- its curve does not move, though its own cl1 does.
  # Measured for codeine, liver x0.5 at 0 and normal at 60: morphine's cl1
  # x0.78 and its drawn curve identical to normal to the last digit.  So the
  # line must follow `physiologyStepsSkipped`, not the row or the cl1.
  liver <- replace(PHYSIOLOGY_DEFAULT, "liver", 0.5)

  # No event, or a lone event at time 0: nothing is held and the line stands
  expect_equal(physiologyMetaboliteRows("codeine"), c(codeine = "morphine"))
  expect_equal(physiologyMetaboliteRows("codeine", held = character(0)),
               c(codeine = "morphine"))
  expect_true(grepl("Changed through its metabolite",
                    paste(as.character(physiologyNote(liver, "codeine")), collapse = ""),
                    fixed = TRUE))

  # The metabolite held: the pair leaves the line
  expect_length(physiologyMetaboliteRows("codeine", held = "morphine"), 0)
  heldNote <- paste(as.character(
    physiologyNote(liver, "codeine", metaboliteHeld = "morphine")), collapse = "")
  expect_false(grepl("Changed through its metabolite", heldNote, fixed = TRUE))

  # ...and is NOT demoted to "no physiology data yet": its metabolite has a
  # row, and the events note is what explains why nothing moved
  expect_false(grepl("no physiology data yet", heldNote, fixed = TRUE))
  expect_false(grepl("codeine", heldNote, fixed = TRUE))

  # The PARENT being held changes nothing: codeine is held in that run too
  # ("the physiology sliders do not change it"), and it is the metabolite's
  # hold that decides, so a held parent alone must not suppress the line
  expect_equal(physiologyMetaboliteRows("codeine", held = "codeine"),
               c(codeine = "morphine"))

  # Each pair is judged on its own metabolite
  both <- c("codeine", "hydrocodone")
  expect_equal(physiologyMetaboliteRows(both, held = "morphine"),
               c(hydrocodone = "hydromorphone"))
  expect_equal(physiologyMetaboliteRows(both, held = c("morphine", "hydromorphone")),
               stats::setNames(character(0), character(0)))

  # A drug with no row and no metabolite row is still "no physiology data yet"
  mixed <- paste(as.character(physiologyNote(liver, c("codeine", "ketorolac"),
                                             metaboliteHeld = "morphine")),
                 collapse = "")
  expect_true(grepl("no physiology data yet", mixed, fixed = TRUE))
  expect_true(grepl("ketorolac", mixed, fixed = TRUE))
})

test_that("the panel names only the drugs these settings move (2026-12-24)", {
  # The pre-existing overstatement: "Changed" was row availability alone, so a
  # liver-only change listed every renally cleared drug while its curve stood
  # still.  Measured at liver x0.5: vancomycin clearance 0.086230 -> 0.086230.
  liver <- replace(PHYSIOLOGY_DEFAULT, "liver", 0.5)
  renal <- replace(PHYSIOLOGY_DEFAULT, "renal", 0.5)
  shown <- function(phys, drugs, ...)
    paste(as.character(physiologyNote(phys, drugs, ...)), collapse = "")

  # physiologyMovedDrugs() reads the factors applyPhysiology() recorded
  entry <- function(...) list(physiology = c(list(factors = PHYSIOLOGY_DEFAULT), list(...)))
  one <- stats::setNames(rep(list(1), length(PHYSIOLOGY_APPLIED_FACTORS)),
                         PHYSIOLOGY_APPLIED_FACTORS)
  unmovedEntry <- list(physiology = c(list(factors = PHYSIOLOGY_DEFAULT), one))
  movedEntry <- unmovedEntry
  movedEntry$physiology$clearance <- 0.5
  expect_equal(physiologyMovedDrugs(list(a = unmovedEntry)), character(0))
  expect_equal(physiologyMovedDrugs(list(a = movedEntry)), "a")
  # A drug with no row has no block at all, which is not "moved"
  expect_equal(physiologyMovedDrugs(list(a = list())), character(0))
  # Not told: NULL, which asks the caller for row availability
  expect_null(physiologyMovedDrugs(NULL))
  # Every recorded factor counts, not the clearance alone
  for (f in PHYSIOLOGY_APPLIED_FACTORS) {
    e <- unmovedEntry
    e$physiology[[f]] <- 2
    expect_equal(physiologyMovedDrugs(stats::setNames(list(e), f)), f,
                 info = paste("factor", f))
  }

  # The note, with the moved set given: the renal-only drug leaves "Changed"
  drugs <- c("vancomycin", "fentanyl", "ketorolac")
  txtL <- shown(liver, drugs, moved = c("fentanyl", "morphine"))
  expect_true(grepl("Changed: </strong>\n    fentanyl", txtL, fixed = TRUE))
  expect_false(grepl("Changed: </strong>\n    vancomycin", txtL, fixed = TRUE))
  # ...and lands under its own heading, NOT under "no physiology data yet",
  # which is the warning for a drug with no row at all
  expect_true(grepl("Not changed by these settings", txtL, fixed = TRUE))
  expect_match(txtL, "Not changed by these settings[^<]*</strong>\\s*\n\\s*vancomycin")
  expect_true(grepl("no physiology data yet", txtL, fixed = TRUE))
  expect_match(txtL, "no physiology data yet[^<]*</strong>\\s*\n\\s*ketorolac")

  # Where the settings do reach it, it is simply Changed and there is no
  # "not changed by these settings" line at all
  txtR <- shown(renal, drugs, moved = c("vancomycin", "fentanyl"))
  expect_true(grepl("Changed: </strong>\n    vancomycin, fentanyl", txtR, fixed = TRUE))
  expect_false(grepl("Not changed by these settings", txtR, fixed = TRUE))

  # The metabolite line takes the same test: a renal-only metabolite under a
  # liver-only change is off it, and its PARENT is what the clinician dosed
  expect_length(physiologyMetaboliteRows("oseltamivir", moved = character(0)), 0)
  expect_equal(physiologyMetaboliteRows("oseltamivir", moved = "oseltamivirCarboxylate"),
               c(oseltamivir = "oseltamivirCarboxylate"))
  pair <- shown(liver, c("oseltamivir", "codeine"), moved = "morphine")
  expect_true(grepl("Changed through its metabolite: </strong>\n    codeine (morphine)",
                    pair, fixed = TRUE))
  expect_match(pair, "Not changed by these settings[^<]*</strong>\\s*\n\\s*oseltamivir")
  expect_false(grepl("no physiology data yet", pair, fixed = TRUE))

  # A model the sliders cannot scale for this patient records no differing
  # factor, so it must be judged on having a ROW or it would vanish from the
  # panel altogether
  skippedTxt <- shown(liver, "vancomycin", skipped = "vancomycin",
                      moved = character(0))
  expect_true(grepl("Not changed for this patient", skippedTxt, fixed = TRUE))
  expect_false(grepl("Not changed by these settings", skippedTxt, fixed = TRUE))

  # Told nothing, the note is exactly what it was before this change
  expect_equal(shown(liver, drugs), shown(liver, drugs, moved = NULL))
  expect_true(grepl("Changed: </strong>\n    vancomycin, fentanyl",
                    shown(liver, drugs, moved = NULL), fixed = TRUE))
})

test_that("an inhaled agent follows its own settings, not the moved set", {
  # The gas branch was already settings-aware (gasMoved): the agents respond
  # to cardiac output, body temperature and their own controls, so a
  # liver-only change must not name them however `moved` reads.
  liver <- replace(PHYSIOLOGY_DEFAULT, "liver", 0.5)
  cardiac <- replace(PHYSIOLOGY_DEFAULT, "cardiac", 0.5)
  shown <- function(phys, ...)
    paste(as.character(physiologyNote(phys, "sevoflurane", ...)), collapse = "")

  quiet <- shown(liver, moved = character(0))
  expect_false(grepl("Changed: ", quiet, fixed = TRUE))
  expect_true(grepl("respond only to cardiac output", quiet, fixed = TRUE))
  # An agent is never "no physiology data yet" nor "not changed by these
  # settings": it has its own sentence
  expect_false(grepl("no physiology data yet", quiet, fixed = TRUE))
  expect_false(grepl("Not changed by these settings", quiet, fixed = TRUE))

  # Cardiac output does reach it, whatever the moved set says
  moved <- shown(cardiac, moved = character(0))
  expect_true(grepl("Changed: </strong>\n    sevoflurane", moved, fixed = TRUE))

  # Body temperature alone reaches it too
  cool <- shown(replace(PHYSIOLOGY_DEFAULT, "temperature", 32), moved = character(0))
  expect_true(grepl("Changed: </strong>\n    sevoflurane", cool, fixed = TRUE))
})


test_that("a drug built through the physiology events is judged on the events", {
  # Devin's live-preview QA of PR 1392 (2026-12-24): with liver x0.5 applied at
  # 0 minutes and normal physiology at 60, the panel named fentanyl under "Not
  # changed by these settings" while its own curve left the comparison ribbon.
  # physiologyEventPK() builds `base` from states[[1]], which is always NORMAL,
  # so applyPhysiology() never runs for it and it records no factors at all --
  # and reading `base` alone answers "not moved" for every drug the events move.
  liver <- replace(physiologyEventNormal(), "liver", 0.5)
  states <- list(physiologyEventNormal(), liver, physiologyEventNormal())

  # One build per state, as physiologyEventPK() makes them: the factors live on
  # the event states, never on the normal base
  built <- lapply(states, function(st) getDrugPK(
    drug = "fentanyl", weight = 70, height = 170, age = 35, sex = "male",
    drugDefaults = getDrugDefaultsGlobal(),
    physiology = st[names(PHYSIOLOGY_DEFAULT)]))
  expect_null(built[[1]][["physiology"]])
  expect_null(built[[3]][["physiology"]])
  expect_lt(built[[2]][["physiology"]]$clearance, 1)

  # physiologyFactorsUnion() carries the moved state's factor onto the base
  u <- Reduce(physiologyFactorsUnion, lapply(built, function(b) b[["physiology"]]),
              init = NULL)
  expect_equal(u$clearance, built[[2]][["physiology"]]$clearance)
  expect_equal(u$v1, 1)
  # Normal states alone leave the entry exactly as it was: nothing recorded
  expect_null(Reduce(physiologyFactorsUnion,
                     list(built[[1]][["physiology"]], built[[3]][["physiology"]]),
                     init = NULL))

  # physiologyEntryFactors() reads it where the entry has no block of its own,
  # which is what makes a drug built through the events count as moved
  expect_equal(physiologyEntryFactors(list(physiologyEventFactors = u)),
               unlist(u[PHYSIOLOGY_APPLIED_FACTORS], use.names = FALSE))
  expect_length(physiologyEntryFactors(list(drug = "x")), 0)
  # The entry's own block still wins over it
  own <- built[[2]][["physiology"]]
  expect_equal(physiologyEntryFactors(list(physiology = own,
                                           physiologyEventFactors = NULL)),
               unlist(own[PHYSIOLOGY_APPLIED_FACTORS], use.names = FALSE))

  expect_equal(physiologyMovedDrugs(list(
    fentanyl = list(physiologyEventFactors = u),
    vancomycin = list(physiologyEventFactors = NULL))), "fentanyl")

  # End to end: physiologyEventPK() records it, so the panel names fentanyl as
  # changed and leaves the renally cleared vancomycin out, with the SAME answer
  # the sliders give without a later event
  events <- physiologyEventsFrom(data.frame(
    Time = c(0, 60), Event = PHYSIOLOGY_EVENT_NAME,
    Settings = c(physiologyEventEncode(liver),
                 physiologyEventEncode(physiologyEventNormal())),
    stringsAsFactors = FALSE))
  expect_equal(nrow(physiologyEventsAfterStart(events)), 2L)
  DT <- data.frame(Drug = c("fentanyl", "vancomycin"), Time = "0", Dose = 100,
                   Units = c("mcg", "mg"), stringsAsFactors = FALSE)
  pk <- function(ev) recalculatePK(
    drugs = NULL, drugDefaults = getDrugDefaultsGlobal(), doseTable = DT,
    age = 35, weight = 70, height = 170, sex = "male",
    physiology = liver[names(PHYSIOLOGY_DEFAULT)], physiologyEvents = ev)

  withEvents <- pk(physiologyEventsAfterStart(events))
  expect_false(is.null(withEvents$fentanyl[["physiologyEventFactors"]]))
  expect_equal(physiologyMovedDrugs(withEvents), "fentanyl")
  # the event at 0 alone, which does not route through physiologyEventPK()
  expect_equal(physiologyMovedDrugs(pk(physiologyEventsFrom(NULL))), "fentanyl")

  note <- as.character(physiologyNote(
    liver[names(PHYSIOLOGY_DEFAULT)], DT$Drug,
    moved = physiologyMovedDrugs(withEvents)))
  expect_true(grepl("Changed: </strong>\n    fentanyl", note, fixed = TRUE))
  expect_true(grepl("Not changed by these settings: </strong>\n    vancomycin",
                    note, fixed = TRUE))
})



test_that("the panel note counts the inhaled agents only when cardiac output moves", {
  drugs <- c("sevoflurane", "oxygen", "ventilation", "propofol")
  txt <- function(p) as.character(physiologyNote(p, drugs))
  low <- txt(c(cardiac = 0.5))
  expect_match(low, "propofol, sevoflurane", fixed = TRUE)
  expect_false(grepl("no physiology data", low))
  expect_false(grepl("oxygen|ventilation", low))
  liver <- txt(c(liver = 0.5))
  # altitude and endobronchial intubation too (Carbon's second repository
  # audit, A2-F24)
  expect_match(liver, "respond only to cardiac output, body temperature and their own settings: altitude, endobronchial intubation, shunt, haemoglobin, metabolism, the respiratory quotient and the I:E ratio.",
               fixed = TRUE)
  # One of those settings moved: the agents are changed, and the note says so
  # (Devin's review of PR 1039)
  moved <- as.character(physiologyNote(c(liver = 0.5), drugs, gasSettings = TRUE))
  expect_match(moved, "propofol, sevoflurane", fixed = TRUE)
  expect_false(grepl("respond only to", moved))
  expect_match(as.character(physiologyNote(NULL, "sevoflurane", gasSettings = TRUE)),
               "Changed: </strong>\\s*sevoflurane")
  expect_false(grepl("no physiology data yet): </strong>sevoflurane", liver, fixed = TRUE))
})

# ---- CodeRabbit on #727 ------------------------------------------------------

test_that("simulateGases() keeps its positional arguments: physiology comes last", {
  args <- names(formals(simulateGases))
  expect_identical(args[1:9], c("doseTable", "weight", "age", "maximum", "cardiacOutput",
                                "uptakeEffect", "circuit", "deadSpace", "oxygenUptake"))
  expect_identical(utils::tail(args, 20),
                   c("physiology", "temperature", "altitude", "endobronchial",
                     "physiologyEvents", "haemoglobin", "shunt", "height", "sex",
                     "adjustToFFM", "volumeConversion", "ieRatio", "metabolism",
                     "respiratoryQuotient", "bicarbonate", "circleVolume", "oxygenStore",
                     "start", "step", "parameters"))
  # The old positional call that turns the uptake coupling off still does.
  expect_equal(simulateGases(SEVO_RUN, 70, 50, 30, NULL, FALSE)$results,
               simulateGases(SEVO_RUN, 70, 50, 30, uptakeEffect = FALSE)$results)
})

test_that("the washout runs on the cardiac output the simulation ran on, an override included", {
  sim <- simulateGases(SEVO_RUN, maximum = 30, cardiacOutput = 5,
                       physiology = c(cardiac = 0.3))
  expect_equal(sim$Qco, 5)
  expect_equal(gasWashout(sim, SEVO_RUN)$Qco, 5)
  expect_equal(gasWashout(sim, SEVO_RUN, cardiacOutput = 3)$Qco, 3)
  expect_equal(gasWashout(simulateGases(SEVO_RUN, maximum = 30,
                                        physiology = c(cardiac = 0.3)), SEVO_RUN)$Qco,
               0.3 * getGasBody(70)$Q_cardiac)
})

test_that("an oral tPeak is re-solved from the oral curve and its lag", {
  # A three-compartment oral model that gives ke0, no tPeak, and an oral tPeak
  # route: the solved tPeak is the peak of the effect site after an oral
  # dose, found here by integrating the whole system on a fine grid.
  X <- list(PK = list(default = list(v1 = 10, v2 = 20, v3 = 50, cl1 = 1, cl2 = 2,
                                     cl3 = 0.5, ka_PO = 0.05,
                                     bioavailability_PO = 1, tlag_PO = 12)),
            ke0 = 0.1, tPeakRoute = "PO", reference = "test")
  pk <- getDrugPK("propofol", 70, 170, 35, "male", model = X)
  ke0 <- pk$PK$default$ke0
  h <- 0.002; n <- 300 / h
  gut <- 1; a1 <- 0; a2 <- 0; a3 <- 0; ce <- 0; best <- 0; tBest <- 0
  for (i in seq_len(n)) {
    c1 <- a1 / 10
    d <- c(-0.05 * gut,
           0.05 * gut - (1 + 2 + 0.5) * c1 + 2 * a2 / 20 + 0.5 * a3 / 50,
           2 * c1 - 2 * a2 / 20, 0.5 * c1 - 0.5 * a3 / 50, ke0 * (c1 - ce))
    gut <- gut + h * d[1]; a1 <- a1 + h * d[2]; a2 <- a2 + h * d[3]
    a3 <- a3 + h * d[4]; ce <- ce + h * d[5]
    if (ce > best) { best <- ce; tBest <- i * h }
  }
  expect_equal(pk$tPeak, 12 + tBest, tolerance = 1e-3)
})

test_that("an oral tPeak counts every depot carrying drug, each with its lag", {
  # Only the second depot carries drug: moving its lag by 120 min moves the
  # peak by 120 min, and the peak is the one-depot peak at that rate and lag.
  model <- function(lag2) list(
    PK = list(default = list(v1 = 10, v2 = 20, v3 = 50, cl1 = 1, cl2 = 2,
                             cl3 = 0.5, ka_PO = 0.05, bioavailability_PO = 1,
                             tlag_PO = 12, ka_PO2 = 0.02, fraction_PO2 = 1,
                             tlag_PO2 = lag2)),
    ke0 = 0.1, tPeakRoute = "PO", reference = "test")
  t30 <- getDrugPK("propofol", 70, 170, 35, "male", model = model(30))$tPeak
  t150 <- getDrugPK("propofol", 70, 170, 35, "male", model = model(150))$tPeak
  expect_equal(t150 - t30, 120, tolerance = 1e-6)
  one <- list(PK = list(default = list(v1 = 10, v2 = 20, v3 = 50, cl1 = 1, cl2 = 2,
                                       cl3 = 0.5, ka_PO = 0.02, bioavailability_PO = 1,
                                       tlag_PO = 30)),
              ke0 = 0.1, tPeakRoute = "PO", reference = "test")
  expect_equal(t30, getDrugPK("propofol", 70, 170, 35, "male", model = one)$tPeak,
               tolerance = 1e-6)
})

test_that("the email workbook records the physiology sliders", {
  rows <- physiologyCovariateRows(c(cardiac = 0.5), 32)
  # The factors, the body temperature, the altitude (R/altitude.R) and
  # endobronchial intubation with its shunt fraction (R/endobronchial.R)
  # and the haemoglobin (R/arterialOxygen.R), and the I:E ratio
  # (R/gasProperties.R), and the metabolism and the respiratory quotient,
  # and the bicarbonate (R/gasCarbonDioxide.R), and the dead space
  expect_equal(nrow(rows), length(PHYSIOLOGY_FACTORS) + 10)
  expect_equal(rows$Value[grepl("Dead space", rows$Covariate)], "30")
  expect_equal(rows$Value[grepl("Bicarbonate", rows$Covariate)], "24")
  expect_equal(rows$Value[grepl("Metabolism", rows$Covariate)], "1")
  expect_equal(rows$Value[grepl("Respiratory quotient", rows$Covariate)], "0.8")
  off <- physiologyCovariateRows(NULL, metabolism = 1.5, respiratoryQuotient = 0.9)
  expect_equal(off$Value[grepl("Metabolism", off$Covariate)], "1.5")
  expect_equal(off$Value[grepl("Respiratory quotient", off$Covariate)], "0.9")
  expect_equal(rows$Value[grepl("I:E ratio", rows$Covariate)], "1:2")
  expect_equal(rows$Value[grepl("Haemoglobin", rows$Covariate)], "15")
  # The shunt under anesthesia without the tube, 50% with it (2026-11-28)
  expect_equal(rows$Value[grepl("Shunt fraction", rows$Covariate)], "10")
  expect_equal(physiologyCovariateRows(NULL, endobronchial = TRUE)$Value[8], "50")
  expect_equal(rows$Value[grepl("Endobronchial", rows$Covariate)], "no")
  expect_equal(rows$Value[grepl("Altitude", rows$Covariate)], "0 (760 Torr)")
  expect_equal(rows$Value[rows$Covariate == "Body temperature (C)"], "32")
  expect_equal(physiologyCovariateRows(NULL)$Value[length(PHYSIOLOGY_FACTORS) + 1], "37")
  expect_equal(rows$Value[rows$Covariate == "Cardiac output (multiple of normal)"], "x0.5")
  expect_equal(rows$Value[rows$Covariate == "Liver function (multiple of normal)"], "normal")
  n <- length(PHYSIOLOGY_FACTORS)
  expect_true(all(physiologyCovariateRows(NULL)$Value[seq_len(n)] == "normal"))
  expect_true(all(utils::head(physiologyCovariateRows("x", "y", "z")$Value, -8) == "unreadable"))
})

# ---- Body temperature (Shafer, 2026-11-16) ----------------------------------
# Hypothermia raises every partition coefficient of a volatile agent by
# exp(-slope (T - 37)), blood by Zhou 2002's slope and each tissue by its own
# (Zhou and Liu 2001; Shafer, 2026-11-27: "use tissue specific slopes"), and
# lowers its MAC along Liu 2001's regression.

test_that("gasPropertiesAt() follows Zhou 2002 and Liu 2001, and is the table at 37 C", {
  p37 <- getGasProperties()
  expect_identical(gasPropertiesAt(NULL), p37)
  expect_identical(gasPropertiesAt(37), p37)
  expect_error(gasPropertiesAt(20), "Invalid body temperature")
  expect_error(gasPropertiesAt(NA_real_), "Invalid body temperature")
  p31 <- gasPropertiesAt(31)
  for (g in c("desflurane", "sevoflurane", "isoflurane")) {
    i <- p37$gas == g
    f <- exp(GAS_SOLUBILITY_TEMPERATURE_SLOPE[[g]] * 6)
    expect_equal(p31$lambda_blood[i], p37$lambda_blood[i] * f)
    # Each tissue by its own slope (Zhou and Liu 2001, Table 1), so
    # tissue:blood moves a little with temperature (it was held fixed until
    # 2026-11-28)
    for (col in names(GAS_TISSUE_TEMPERATURE_SLOPE))
      expect_equal(p31[[col]][i], p37[[col]][i] * exp(GAS_TISSUE_TEMPERATURE_SLOPE[[col]][[g]] * 6))
  }
  # Zhou 2002's own regression for isoflurane at a haematocrit of 40%:
  # ln(lambda) = -0.0382 T + 0.0154 HCT + 1.120, so lambda(31) / lambda(37).
  zhou <- function(T) exp(-0.0382 * T + 0.0154 * 40 + 1.120)
  i <- p37$gas == "isoflurane"
  expect_equal(p31$lambda_blood[i] / p37$lambda_blood[i], zhou(31) / zhou(37))
  # Liu 2001: MAC = 0.0784 T - 1.203, so the ratio of the line at 31 and 37.
  expect_equal(gasMacTemperatureFactor(31), (0.0784 * 31 - 1.203) / (0.0784 * 37 - 1.203))
  expect_equal(p31$MAC40[i], p37$MAC40[i] * gasMacTemperatureFactor(31))
  # About 4.6% of normothermic MAC a degree.
  expect_equal(1 - gasMacTemperatureFactor(36), 0.0784 / (0.0784 * 37 - 1.203))
  # Nitrogen and oxygen are unchanged; nitrous oxide has its own test, below.
  other <- !p37$gas %in% c(names(GAS_SOLUBILITY_TEMPERATURE_SLOPE), "nitrousOxide")
  expect_identical(p31[other, ], p37[other, ])
})

test_that("hypothermia slows the rise of FA/FI, most for the more soluble agent, and lowers MAC", {
  run <- function(agent, dose, T) {
    dt <- data.frame(Drug = c(agent, "oxygen", "air", "ventilation"), Time = 0,
                     Dose = c(dose, 3, 3, 6))
    sim <- simulateGases(dt, maximum = 30, temperature = T)
    r <- sim$results
    a <- function(d, s, t) { x <- r[r$Drug == d & r$Site == s, ]; stats::approx(x$Time, x$Y, t)$y }
    list(fafi = a(agent, "Alveolar", 2) / dose, mac = a("MAC", "MAC", 30),
         sim = sim, et = a(agent, "Alveolar", 30))
  }
  iso37 <- run("isoflurane", 1.2, 37); iso31 <- run("isoflurane", 1.2, 31)
  des37 <- run("desflurane", 6, 37);   des31 <- run("desflurane", 6, 31)
  expect_lt(iso31$fafi, iso37$fafi)
  expect_lt(des31$fafi, des37$fafi)
  expect_lt(iso31$fafi / iso37$fafi, des31$fafi / des37$fafi)
  # The summed MAC is end-tidal over the hypothermic MAC.
  expect_equal(iso31$mac,
               iso31$et / macForAge(gasPropertiesAt(31)$MAC40[gasPropertiesAt(31)$gas == "isoflurane"], 50),
               tolerance = 1e-6)
  expect_gt(iso31$mac, iso37$mac)
  # The body carries the temperature, so the washout uses the same properties.
  expect_equal(iso31$sim$body$temperature, 31)
  expect_null(iso37$sim$body$temperature)
  dt <- data.frame(Drug = c("isoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(1.2, 3, 3, 6))
  w <- gasWashout(iso31$sim, dt)
  expect_equal(w$body$temperature, 31)
  expect_true(all(is.finite(gasRecoveryTime(w, "isoflurane", 0.3))))
  # Nitrous oxide: more soluble in the cold (Allott 1973), so FA/FI rises
  # more slowly; its MAC falls (Antognini 1994), so the summed MAC rises.
  n2o <- data.frame(Drug = c("nitrousOxide", "oxygen", "ventilation"), Time = 0, Dose = c(4, 2, 6))
  cold <- simulateGases(n2o, maximum = 30, temperature = 31)$results
  warm <- simulateGases(n2o, maximum = 30)$results
  et <- function(r) { x <- r[r$Drug == "nitrousOxide" & r$Site == "Alveolar", ]; stats::approx(x$Time, x$Y, 2)$y }
  expect_lt(et(cold), et(warm))
  mac <- function(r) { x <- r[r$Drug == "MAC", ]; stats::approx(x$Time, x$Y, 30)$y }
  expect_gt(mac(cold), mac(warm))
})

test_that("nitrous oxide MAC follows Antognini 1994's regression in rats", {
  # MAC = 0.03827 T + 0.3836 atm (Figure 1): the ratio of its values at the
  # two groups' mean temperatures, 37.5 and 29.7 C
  mac <- function(T) 0.03827 * T + 0.3836
  ratio <- gasMacTemperatureFactor(29.7, "nitrousOxide") /
    gasMacTemperatureFactor(37, "nitrousOxide") / (mac(29.7) / mac(37))
  expect_equal(ratio, 1, tolerance = 1e-12)
  expect_equal(gasMacTemperatureFactor(37, "nitrousOxide"), 1)
  # About 2.1% per degree at 37 C, 19% lower at 28 C (the paper's Table 1:
  # 20% over 38 to 28 C), half the volatile agents' fall
  expect_equal(1 - gasMacTemperatureFactor(36, "nitrousOxide"), 0.0213, tolerance = 0.01)
  expect_equal(gasMacTemperatureFactor(28, "nitrousOxide"), 0.809, tolerance = 1e-3)
  expect_gt(gasMacTemperatureFactor(28, "nitrousOxide"), gasMacTemperatureFactor(28))
  p <- gasPropertiesAt(28)
  p37 <- getGasProperties()
  n <- p$gas == "nitrousOxide"
  expect_equal(p$MAC40[n], p37$MAC40[n] * gasMacTemperatureFactor(28, "nitrousOxide"))
  # Allott 1973: 2.33%/C in blood and the aqueous tissues (Table II), 1.13%/C
  # in fat (Table III)
  expect_equal(p$lambda_blood[n], p37$lambda_blood[n] * exp(0.0233 * 9))
  expect_equal(p$tg_brain[n], p37$tg_brain[n] * exp(0.0233 * 9))
  expect_equal(p$tg_muscle[n], p37$tg_muscle[n] * exp(0.0233 * 9))
  expect_equal(p$tg_fat[n], p37$tg_fat[n] * exp(0.0113 * 9))
  expect_equal(p[p$gas %in% c("nitrogen", "oxygen"), ], p37[p37$gas %in% c("nitrogen", "oxygen"), ])
})

test_that("the brain-and-heart share is Williams and Leggett's reference man", {
  # Table 17: brain 12% and heart 4% of resting cardiac output, 35-year-old male
  expect_equal(PHYSIOLOGY_GAS_PROTECTED_SHARE, 0.16)
})

test_that("the temperature slider's value is read safely, and the note says what it changes", {
  expect_equal(bodyTemperatureFromInput(NULL), 37)
  expect_equal(bodyTemperatureFromInput("x"), 37)
  expect_equal(bodyTemperatureFromInput(20), PHYSIOLOGY_TEMPERATURE_MIN)
  expect_equal(bodyTemperatureFromInput(33.5), 33.5)
  drugs <- c("sevoflurane", "nitrousOxide", "oxygen", "propofol")
  cold <- gsub("\\s+", " ", as.character(physiologyNote(PHYSIOLOGY_DEFAULT, drugs, temperature = 32)))
  # Body temperature now acts on the intravenous drugs with a physiology row
  # too (physiologyTemperatureFactor())
  expect_match(cold, "Changed: </strong> propofol, sevoflurane, nitrousOxide </p>", fixed = TRUE)
  expect_no_match(cold, "Not changed by body temperature", fixed = TRUE)
  expect_null(physiologyNote(PHYSIOLOGY_DEFAULT, drugs, temperature = 37))
})

test_that("body temperature lowers elimination capacity, not blood flow", {
  # Shafer, 2026-11-16: one factor exp(theta (T - 37)), theta = -log(1 - 0.0637)
  # (Michelsen 2001's 6.37% per degree), on hepatic intrinsic clearance inside
  # the well-stirred model, on renal clearance and on every other route
  theta <- -log(1 - 0.0637)
  expect_equal(physiologyTemperatureFactor(c(temperature = 28)), exp(-9 * theta))
  expect_equal(physiologyTemperatureFactor(NULL), 1)
  expect_equal(1 - physiologyTemperatureFactor(c(temperature = 36)), 0.0637)
  # The physiology vector carries it, checked as the slider is
  expect_equal(checkPhysiology(NULL)[["temperature"]], 37)
  expect_error(checkPhysiology(c(temperature = 20)), "temperature")
  expect_false(physiologyIsNormal(c(temperature = 33)))
  expect_true(physiologyIsNormal(c(temperature = 37)))
  # Every route of a drug cleared without blood flow limits falls by the factor
  row <- data.frame(fraction_renal = 0.2, fraction_hepatic = 0.5, extraction_ratio = 1e-9,
                    renal_extraction_ratio = NA)
  f <- exp(-9 * theta)
  expect_equal(physiologyClearanceFactor(row, checkPhysiology(c(temperature = 28))),
               f, tolerance = 1e-6)
  # A flow-limited drug changes less: the well-stirred model, liver x f
  row$extraction_ratio <- 0.9
  p <- checkPhysiology(c(temperature = 28))
  expect_equal(physiologyClearanceFactor(row, p),
               0.2 * f + 0.5 * hepaticClearanceFactor(0.9, 1, f) + 0.3 * f)
  expect_gt(physiologyClearanceFactor(row, p), f)
  # Propofol (hepatic E 0.87, renal E 0.58) keeps 82% of its clearance at
  # 28 C at normal blood flow, and Bartosova 2026's 42% only when the
  # cardiac slider also lowers flow (recorded in R/physiology.R)
  pk <- function(...) getDrugPK("propofol", 70, 170, 40, "male", physiology = c(...))$PK$default
  ratio <- pk(temperature = 28)$cl1 / pk()$cl1
  expect_equal(ratio, 0.816, tolerance = 2e-3)
  expect_lt(pk(temperature = 28, cardiac = 0.4)$cl1 / pk()$cl1, 0.5)
  # Volumes, intercompartmental clearances and ke0 do not move
  expect_equal(pk(temperature = 28)$v1, pk()$v1)
  expect_equal(pk(temperature = 28)$cl2, pk()$cl2)
  # A drug without a physiology row is unchanged
  expect_null(physiologyRow("notADrug"))
  # The summary says it
  expect_match(physiologySummary(c(temperature = 31)), "31 °C", fixed = TRUE)
})

test_that("the physiology panel opens on what the sliders are for (Shafer, 2026-11-17)", {
  html <- as.character(physiologyPanel())
  intro <- regexpr('id="physiology-intro"', html, fixed = TRUE)
  controls <- regexpr('id="physiology-controls"', html, fixed = TRUE)
  expect_gt(intro, 0)
  expect_gt(controls, intro)
  # The controls start hidden, and hold the multiples and the temperature;
  # the reset and the note follow them
  expect_match(html, 'id="physiology-controls" style="display: none;"', fixed = TRUE)
  tail <- substring(html, controls)
  for (id in c(physiologyInputId(PHYSIOLOGY_FACTORS), "physiology_temperature",
               "physiologyReset", "physiologyTime", "physiologyApply", "physiologyNote"))
    expect_match(tail, paste0('id="', id, '"'), fixed = TRUE)
  # The ventilated patient's controls come before the statement, shown with
  # a ventilation row and without the button (Shafer, 2026-11-30)
  head <- substring(html, 1, intro)
  for (id in c("physiology_altitude", "endobronchialIntubation", "physiology_shunt"))
    expect_match(head, paste0('id="', id, '"'), fixed = TRUE)
  # The statement: covariates belong in the Patient Profile, and a button
  # shows the sliders
  introHtml <- substring(html, intro, controls)
  expect_match(introHtml, "Patient Profile", fixed = TRUE)
  expect_match(introHtml, "covariate", fixed = TRUE)
  expect_match(introHtml, "physiology-continue", fixed = TRUE)
  expect_match(introHtml, 'data-help-page="models/physiology"', fixed = TRUE)
  # The temperature tip no longer says it spares the intravenous drugs
  expect_false(grepl("does not change the intravenous", html, fixed = TRUE))
  # The browser shows the controls on the button or the server's message
  js <- paste(readLines(system.file("www", "app.js", package = "stanpumpR")),
              collapse = "\n")
  expect_match(js, "'.physiology-continue'", fixed = TRUE)
  expect_match(js, "addCustomMessageHandler('physiology_show'", fixed = TRUE)
})

test_that("a session whose physiology is off normal is shown the sliders", {
  shiny::testServer(app_server, {
    messages <- character(0)
    reveals <- logical(0)
    session$sendCustomMessage <- function(type, message) {
      messages <<- c(messages, type)
      if (type == "physiology_show") reveals <<- c(reveals, isTRUE(message$reveal))
    }
    shown <- function() sum(messages == "physiology_show")
    applyPhysiologyInputs(session, physiology_cardiac = 0, physiology_liver = 0,
                          physiology_renal = 0, physiology_gi = 0,
                          physiology_temperature = PHYSIOLOGY_TEMPERATURE_DEFAULT)
    session$flushReact()
    expect_equal(shown(), 0)
    # A link or a scenario setting cardiac output to half (an event, since
    # 2026-12-04: R/physiologyApply.R)
    applyPhysiologyInputs(session, physiology_cardiac = log10(0.5))
    session$flushReact()
    expect_gte(shown(), 1)
    # Body temperature alone is a change too
    before <- shown()
    applyPhysiologyInputs(session, physiology_cardiac = 0, physiology_temperature = 32)
    session$flushReact()
    expect_gt(shown(), before)
    expect_true(all(reveals))
    # A ventilated patient's control alone opens the section and leaves the
    # statement: it is not behind the button (Devin's review of PR 1095)
    reveals <- logical(0)
    applyPhysiologyInputs(session, physiology_temperature = PHYSIOLOGY_TEMPERATURE_DEFAULT,
                          physiology_shunt = 20)
    session$flushReact()
    expect_gte(length(reveals), 1)
    expect_false(reveals[length(reveals)])
  })
})

test_that("an extraction ratio computed from the hepatic share (Shafer, 2026-11-17)", {
  # Williams and Leggett 1989: 25% of 6.7 L/min
  expect_equal(PHYSIOLOGY_HEPATIC_BLOOD_FLOW, 1.675)
  expect_equal(computedExtractionRatio(1, 0.8375), 0.5)
  expect_equal(computedExtractionRatio(0.5, 0.8375, bloodPlasma = 0.5), 0.5)
  # A hepatic blood clearance above hepatic blood flow cannot be well stirred
  expect_true(is.na(computedExtractionRatio(1, 2)))
})

test_that("a metabolite formed from PART of the clearance is not one the sliders can scale", {
  # bupropion forms hydroxybupropion from a fixed 10% of CL/F, so the blended
  # clearance factor need not be the factor of the route that forms it
  X <- bupropion(70, 170, 35, "male")
  expect_false(is.null(X$metabolite))
  expect_false(metaboliteScalable(X))
  expect_true(physiologyUnsupported(X))
  expect_true(physiologyUnsupported(list(biliaryStore = list())))
  # A transit compartment between formation and the metabolite stays refused
  # too, so the local anaesthetics' rows are unchanged (metaboliteScalable())
  expect_false(metaboliteScalable(lidocaine(70, 170, 35, "male")))
  expect_false(metaboliteScalable(ropivacaine(70, 170, 35, "male")))
})

test_that("a child's chosen model the sliders cannot scale is skipped, and said", {
  low <- c(liver = 0.5, renal = 0.5, cardiac = 0.5, gi = 1)
  # vincristine chooses vincristinePediatric (target binding) for a child
  child <- getDrugPK("vincristine", 20, 110, 5, "male", physiology = low)
  expect_true(isTRUE(child$slidersSkipped))
  expect_null(child[["physiology", exact = TRUE]])
  normal <- getDrugPK("vincristine", 20, 110, 5, "male")
  expect_equal(child$PK[[1]]$cl1, normal$PK[[1]]$cl1)
  # The adult's model is changed
  adult <- getDrugPK("vincristine", 70, 170, 35, "male", physiology = low)
  expect_null(adult$slidersSkipped)
  expect_lt(adult$PK[[1]]$cl1,
            getDrugPK("vincristine", 70, 170, 35, "male")$PK[[1]]$cl1)
  note <- as.character(physiologyNote(low, "vincristine", skipped = "vincristine"))
  expect_match(note, "Not changed for this patient", fixed = TRUE)
  expect_false(grepl("Changed: ", note, fixed = TRUE))
})

test_that("the chemotherapy rows move clearance by their routes (2026-11-17)", {
  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  # carboplatin: renal 0.71, nothing hepatic
  expect_equal(cl("carboplatin", physiology = c(renal = 0.1)) / cl("carboplatin"),
               0.71 * 0.1 + 0.29, tolerance = 1e-6)
  expect_equal(cl("carboplatin", physiology = c(liver = 0.1)), cl("carboplatin"))
  # docetaxel: almost all hepatic, capacity limited at E 0.4
  r <- physiologyRow("docetaxel")
  expect_equal(cl("docetaxel", physiology = c(liver = 0.5)) / cl("docetaxel"),
               0.03 + 0.97 * hepaticClearanceFactor(r$extraction_ratio, 1, 0.5),
               tolerance = 1e-6)
  # daunorubicin takes the cladribine pattern (Shafer, 2026-12-25, "Write the
  # three rows on the cladribine pattern").  Its clearance, 115 L/h, is above
  # hepatic blood flow at a B:P of 1, so no hepatic share is computed and the
  # liver slider leaves it alone -- as it did while the drug was held back.
  # What the row adds is the temperature factor: a drug with no row takes none
  # of it, so a cooled patient's clearance did not fall at all.
  dauno <- physiologyRow("daunorubicin")
  expect_false(is.null(dauno))
  expect_equal(dauno$fraction_hepatic, 0)
  expect_true(is.na(dauno$extraction_ratio))
  expect_equal(cl("daunorubicin", physiology = c(liver = 0.1)), cl("daunorubicin"))
  expect_equal(cl("daunorubicin", physiology = c(temperature = 32)) / cl("daunorubicin"),
               physiologyTemperatureFactor(c(temperature = 32)), tolerance = 1e-6)
})

test_that("the antiseizure rows survive the interactions' rebuilds (2026-11-18)", {
  doses <- data.frame(Drug = c("valproate", "lamotrigine"), Time = c(0, 0),
                      Dose = c(500, 100), Units = c("mg PO bid", "mg PO bid"))
  events <- data.frame(Time = numeric(0), Event = character(0))
  level <- function(physiology) {
    s <- simulateDrugsWithCovariates(doses, events, 70, 170, 50, "male", 14 * 1440,
                                     FALSE, antiseizureInteractions = TRUE,
                                     physiology = physiology)
    stats::approx(s$lamotrigine$wide$Time, s$lamotrigine$wide$Plasma,
                  xout = 13 * 1440)$y
  }
  normal <- level(NULL)
  # Half the liver's capacity: lamotrigine is 0.906 hepatic at a low E, so
  # its clearance falls by nearly half and its level rises
  expect_gt(level(c(liver = 0.5)) / normal, 1.5)
  # Renal function moves it little (0.094 renal)
  expect_lt(abs(level(c(renal = 0.5)) / normal - 1), 0.1)
  # ethosuximide: Bauer 1982's renal share at steady state
  expect_equal(physiologyRow("ethosuximide")$fraction_renal, 0.25)
})

test_that("the remaining anaesthetic rows (2026-11-18)", {
  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  for (d in c("fentanyl", "sufentanil", "hydromorphone", "ketamine",
              "rocuronium", "vecuronium"))
    expect_false(is.null(physiologyRow(d)), info = d)
  # sufentanil: Lange's measured 0.92, hepatic 0.62, renal 0.02, the rest
  # outside both
  r <- physiologyRow("sufentanil")
  expect_equal(cl("sufentanil", physiology = c(liver = 0.5)) / cl("sufentanil"),
               0.38 + 0.62 * hepaticClearanceFactor(0.92, 1, 0.5),
               tolerance = 1e-6)
  # rocuronium: a third renal, so the renal slider moves it by a third
  expect_equal(cl("rocuronium", physiology = c(renal = 0.1)) / cl("rocuronium"),
               0.33 * 0.1 + 0.67, tolerance = 1e-6)
  # hydromorphone's oral first pass follows its extraction ratio
  expect_true(physiologyRow("hydromorphone")$oral_first_pass)
  expect_lt(getDrugPK("hydromorphone", 70, 170, 35, "male",
                      physiology = c(liver = 2))$PK[[1]]$bioavailability_PO,
            getDrugPK("hydromorphone", 70, 170, 35, "male")$PK[[1]]$bioavailability_PO)
})

test_that("the high-extraction drugs (2026-11-18)", {
  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  # A high-extraction drug follows cardiac output more than liver function
  for (d in c("propranolol", "naloxone", "nicardipine")) {
    r <- physiologyRow(d)
    expect_gt(r$extraction_ratio, 0.6, label = d)
    flow <- cl(d, physiology = c(cardiac = 0.5)) / cl(d)
    capacity <- cl(d, physiology = c(liver = 0.5)) / cl(d)
    expect_lt(flow, capacity, label = d)
  }
  # metoprolol's oral first pass follows its extraction ratio
  expect_true(physiologyRow("metoprolol")$oral_first_pass)
  # A clearance above hepatic blood flow is still never FORCED into a hepatic
  # share.  Since 2026-12-25 it takes the cladribine pattern instead, which
  # reverses the hold of 2026-11-18 (Shafer: "Write the three rows on the
  # cladribine pattern"): fraction_hepatic stays 0 and no extraction ratio is
  # computed, so the liver slider leaves these drugs exactly as alone as it did
  # while they had no row, and the gain is the temperature factor that every
  # enzymatic route takes and a drug with no row takes none of.
  for (d in c("oxymorphone", "labetalol")) {
    r <- physiologyRow(d)
    expect_false(is.null(r), info = d)
    expect_equal(r$fraction_hepatic, 0, label = d)
    expect_true(is.na(r$extraction_ratio), info = d)
    expect_equal(cl(d, physiology = c(liver = 0.1)), cl(d), label = d)
    expect_equal(cl(d, physiology = c(temperature = 32)) / cl(d),
                 physiologyTemperatureFactor(c(temperature = 32)),
                 tolerance = 1e-6, label = d)
  }
})

test_that("the kidney-cleared drugs (2026-11-18)", {
  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  # amikacin: 0.98 renal, nothing hepatic, so the renal slider carries it
  # and the liver slider does nothing
  expect_equal(cl("amikacin", physiology = c(renal = 0.5)) / cl("amikacin"),
               0.98 * 0.5 + 0.02, tolerance = 1e-6)
  expect_equal(cl("amikacin", physiology = c(liver = 0.1)), cl("amikacin"))
  # metformin and gabapentin are wholly renal
  for (d in c("metformin", "gabapentin"))
    expect_equal(cl(d, physiology = c(renal = 0.1)) / cl(d), 0.1,
                 tolerance = 1e-6, label = d)
})

test_that("the local anaesthetics (2026-11-18)", {
  # bupivacaine and mepivacaine have rows; lidocaine and ropivacaine form
  # their toxic metabolites at their own rate and are not scaled
  expect_false(is.null(physiologyRow("bupivacaine")))
  expect_false(is.null(physiologyRow("mepivacaine")))
  expect_true(physiologyUnsupported(lidocaine(70, 170, 35, "male")))
  expect_true(physiologyUnsupported(ropivacaine(70, 170, 35, "male")))
})

test_that("a metabolite-only row scales the metabolite and leaves the parent alone (2026-12-17)", {
  # oseltamivirCarboxylate and tenofovir have rows; their parents deliberately
  # do not.  Both parents are prodrug-like: oseltamivir is cleared almost
  # wholly by conversion and tenofovir alafenamide by intracellular hydrolysis
  # in hepatocytes AND lymphoid cells, and both have an APPARENT clearance
  # above hepatic blood flow, so neither can carry a computed extraction
  # ratio (docs/physiology-metabolite-rows.md).  The metabolite is the active
  # moiety in each case and is renally cleared, so the row goes there.
  for (m in c("oseltamivirCarboxylate", "tenofovir"))
    expect_false(is.null(physiologyRow(m)), info = m)
  for (p in c("oseltamivir", "tenofovirAlafenamide"))
    expect_null(physiologyRow(p), info = p)

  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  for (pair in list(c("oseltamivir", "oseltamivirCarboxylate"),
                    c("tenofovirAlafenamide", "tenofovir")))
  {
    parent <- pair[1]; metabolite <- pair[2]
    row <- physiologyRow(metabolite)
    expect_equal(row$fraction_hepatic, 0, info = metabolite)
    # fraction_hepatic 0 needs no extraction ratio, which is what lets these
    # rows exist at all: physiologyClearanceFactor() only reads E when fh > 0
    expect_true(is.na(row$extraction_ratio), info = metabolite)

    # The metabolite's own clearance follows the kidney slider, by the row's
    # own arithmetic (fr x renal + the remainder no slider changes)
    for (v in c(0.1, 0.5, 2))
      expect_equal(cl(metabolite, physiology = c(renal = v)) / cl(metabolite),
                   row$fraction_renal * v + (1 - row$fraction_renal),
                   tolerance = 1e-9, info = paste(metabolite, "renal", v))
    # and not the liver's or the gut's
    expect_equal(cl(metabolite, physiology = c(liver = 0.1)), cl(metabolite),
                 info = metabolite)
    expect_equal(cl(metabolite, physiology = c(gi = 0.1)), cl(metabolite),
                 info = metabolite)

    # THE POINT OF A METABOLITE-ONLY ROW: the parent is untouched by every
    # slider, because it has no row of its own.  Asserted as "unchanged"
    # rather than through physiologyUnsupported(), which PR 1357's
    # metaboliteScalable() will flip for these parents without changing
    # anything here -- a row is applied only to a drug that HAS one.
    for (f in list(c(renal = 0.1), c(liver = 0.1), c(cardiac = 0.5), c(gi = 0.1)))
      expect_equal(cl(parent, physiology = f), cl(parent),
                   info = paste(parent, names(f)))

    # And the parent still builds with its metabolite resolved, carrying the
    # SCALED metabolite: the drawn curve is what moves, not just the
    # metabolite's own model.  The metabolite's own elimination rate constant
    # rides in the parent's PK set as one of metabolite$coefs$lambda, and it
    # is found by matching the metabolite model's k10 -- NOT by taking the
    # smallest lambda, which for a two-compartment parent such as oseltamivir
    # is the PARENT's own slow eigenvalue (0.000577 /min, below the
    # carboxylate's 0.001727) and does not move with the kidney at all.
    carried <- function(...) {
      X <- getDrugPK(parent, 70, 170, 35, "male", ...)
      s <- getDrugPK(metabolite, 70, 170, 35, "male", ...)$PK[[1]]
      k10 <- s$cl1 / s$v1
      list(k10 = k10,
           present = any(abs(X$PK[[1]]$metabolite$coefs$lambda - k10) < 1e-12))
    }
    base <- carried()
    kidney <- carried(physiology = c(renal = 0.5))
    liverDown <- carried(physiology = c(liver = 0.1))
    for (s in list(base, kidney, liverDown))
      expect_true(s$present, info = parent)
    expect_equal(kidney$k10 / base$k10,
                 row$fraction_renal * 0.5 + (1 - row$fraction_renal),
                 tolerance = 1e-9, info = parent)
    expect_equal(liverDown$k10, base$k10, tolerance = 1e-12, info = parent)
  }

  # The label figures these rows rest on, so a later reading cannot drift:
  # the carboxylate is ">99%" renal and the model's clearance IS the label's
  # renal clearance of 18.8 L/h, to a tenth
  expect_equal(physiologyRow("oseltamivirCarboxylate")$fraction_renal, 0.99)
  expect_equal(cl("oseltamivirCarboxylate") * 60, 21.4, tolerance = 0.05)
  # tenofovir's 1 is best judgement from a qualitative label statement, as
  # sotalol's 0.9 is; no label in papers/labels/ prints a fraction for the
  # metabolite itself
  expect_equal(physiologyRow("tenofovir")$fraction_renal, 1)
  expect_equal(physiologyRow("tenofovir")$verification, "read_full_text")
})

test_that("intravenous amiodarone is wholly hepatic and capacity limited (2026-12-17)", {
  cl <- function(...) getDrugPK("amiodaroneIV", 70, 170, 35, "male", ...)$PK[[1]]$cl1
  r <- physiologyRow("amiodaroneIV")
  expect_false(is.null(r))
  expect_equal(r$fraction_renal, 0)
  expect_equal(r$fraction_hepatic, 1)
  # Renal excretion of unchanged amiodarone is negligible and renal impairment
  # does not alter its disposition (Cordarone label 12.3), so the kidney
  # slider leaves it exactly alone
  expect_equal(cl(physiology = c(renal = 0.1)), cl())
  # Low extraction (E 0.168), so halving the liver nearly halves clearance
  expect_equal(cl(physiology = c(liver = 0.5)) / cl(),
               hepaticClearanceFactor(r$extraction_ratio, 1, 0.5), tolerance = 1e-6)
  expect_gt(cl(physiology = c(liver = 0.5)) / cl(), 0.5)
  expect_lt(cl(physiology = c(liver = 0.5)) / cl(), 0.56)
  # And halving the cardiac output barely moves it, which is what Vadiei 1996
  # (PMID 8877676) measured: amiodarone clearance 134, 117 and 104 mL/h/kg
  # across normal, moderate and severe LV dysfunction, P = 0.63
  expect_equal(cl(physiology = c(cardiac = 0.5)) / cl(),
               hepaticClearanceFactor(r$extraction_ratio, 0.5, 1), tolerance = 1e-6)
  expect_gt(cl(physiology = c(cardiac = 0.5)) / cl(), 0.84)   # 0.856
  # The long-term oral entry and its metabolite have rows of their own since
  # Shafer lifted the metabolite refusal narrowly (2026-12-17); all three are
  # wholly hepatic, so none of them responds to the kidney slider
  for (d in c("amiodarone", "desethylamiodarone"))
  {
    expect_equal(physiologyRow(d)$fraction_renal, 0, info = d)
    expect_equal(physiologyRow(d)$fraction_hepatic, 1, info = d)
  }
})

test_that("a metabolite formed from the WHOLE clearance moves with it (2026-12-17)", {
  # Shafer, 2026-12-17: "Lift it narrowly".  amiodarone's whole clearance is
  # formation of desethylamiodarone, so kFormation is the parent's own k10 and
  # applyPhysiology() has to carry it with the clearance.
  X <- amiodarone(70, 170, 35, "male")
  expect_true(metaboliteScalable(X))
  expect_false(physiologyUnsupported(X))
  expect_equal(X$metabolite$kFormation, X$PK[[1]]$cl1 / X$PK[[1]]$v1,
               tolerance = 1e-12)

  row <- physiologyRow("amiodarone")
  p <- checkPhysiology(c(liver = 0.5, cardiac = 0.7))
  Y <- applyPhysiology(X, row, p)
  # THE INVARIANT: formation is still exactly what the parent eliminates
  expect_equal(Y$metabolite$kFormation, Y$PK[[1]]$cl1 / Y$PK[[1]]$v1,
               tolerance = 1e-10)
  # and it moved, by the clearance factor over the central-volume factor
  expect_equal(Y$metabolite$kFormation / X$metabolite$kFormation,
               physiologyClearanceFactor(row, p) /
                 0.7 ^ PHYSIOLOGY_V1_CARDIAC_EXPONENT, tolerance = 1e-10)
  # Left unscaled it would have made mass: at steady state under a constant
  # daily dose the formation flux is the dose rate x v1Factor / clFactor, so
  # halving the liver would form the metabolite at about twice the rate
  # amiodarone is given
  half <- checkPhysiology(c(liver = 0.5))
  expect_gt(1 / physiologyClearanceFactor(row, half), 1.85)   # 1.903

  # The metabolite's own clearance moves too, through its own row: getDrugPK()
  # passes physiology into the recursive call that resolves it
  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  expect_lt(cl("desethylamiodarone", physiology = half),
            cl("desethylamiodarone"))
  # So the steady-state ratio of metabolite to parent, which is CL_parent over
  # CL_metabolite when every bit of the parent's clearance is formation, is
  # nearly unchanged by the liver slider: both moieties rise together, which
  # is the direction every human source gives.  No simulation is needed -- at
  # steady state the formation flux, the dose rate and the metabolite's
  # elimination are one and the same.
  ratio <- function(...) cl("amiodarone", ...) / cl("desethylamiodarone", ...)
  expect_equal(ratio(), 0.9016, tolerance = 1e-3)
  expect_equal(ratio(physiology = half) / ratio(), 1, tolerance = 0.01)
  expect_false(isTRUE(all.equal(ratio(physiology = half), ratio(),
                                tolerance = 1e-6)))

  # HOW nearly, across the WHOLE slider range and not just a halved liver:
  # the two extraction ratios are 0.097 and 0.107, so the factors are close
  # but not equal, and the corners of the range are where they diverge most.
  # Pinned because the header, the help page and the row's own note state the
  # bound, and the first version of them claimed half a per cent everywhere,
  # which is true only near the middle (CodeRabbit on PR 1357, 2026-12-17,
  # which found 4.8% at cardiac x0.1; the worst corner is 9.3%).
  corners <- expand.grid(cardiac = c(PHYSIOLOGY_MIN, 0.5, 1, 2, PHYSIOLOGY_MAX),
                         liver   = c(PHYSIOLOGY_MIN, 0.5, 1, 2, PHYSIOLOGY_MAX))
  moved <- mapply(function(q, l) {
    f <- checkPhysiology(c(cardiac = q, liver = l))
    hepaticClearanceFactor(row$extraction_ratio, q, l) /
      hepaticClearanceFactor(physiologyRow("desethylamiodarone")$extraction_ratio, q, l)
  }, corners$cardiac, corners$liver)
  expect_equal(max(abs(moved - 1)), 0.0934, tolerance = 1e-3)
  expect_equal(unname(moved[corners$cardiac == 0.1 & corners$liver == 1]), 1.0481,
               tolerance = 1e-3)
  # NOT "they always move the same way": that reading of the quotient is wrong,
  # and the comment here claimed it while the assertion only bounded the
  # quotient (CodeRabbit on PR 1357, 2026-12-17, its second catch of this
  # same mistake -- prose asserting more than the test checks).  A factor is
  # 1 when E = q(l - 1)/(l - q), so the parent and the metabolite straddle 1,
  # one clearance rising while the other falls, exactly where that E* lies
  # between 0.097 and 0.107: a thin band, 0.15% of the slider range, which
  # includes ordinary settings such as cardiac x0.5 with liver x1.13.
  ep <- row$extraction_ratio
  em <- physiologyRow("desethylamiodarone")$extraction_ratio
  fp <- hepaticClearanceFactor(ep, 0.5, 1.13)
  fm <- hepaticClearanceFactor(em, 0.5, 1.13)
  expect_gt(fp, 1)                      # the parent's clearance rises
  expect_lt(fm, 1)                      # the metabolite's falls
  expect_equal(0.5 * (1.13 - 1) / (1.13 - 0.5), 0.10317, tolerance = 1e-4)

  # The two factors coincide exactly on the cardiac == liver line, and only
  # there, which is why the band hugs it.
  qs <- seq(PHYSIOLOGY_MIN, PHYSIOLOGY_MAX, length.out = 50)
  expect_equal(hepaticClearanceFactor(ep, qs, qs),
               hepaticClearanceFactor(em, qs, qs), tolerance = 1e-12)

  # What IS true over the whole range, and is the claim worth making: the
  # metabolite never overtakes the parent.  0.9016 x the largest quotient is
  # 0.9858, so the ratio never reaches 1 and the two curves do not cross.
  expect_lt(0.9016 * max(moved), 1)
  expect_true(all(moved > 0.9 & moved < 1.1))

  # Neither the kidney slider nor the gut's touches the pair
  expect_equal(cl("amiodarone", physiology = c(renal = 0.1)), cl("amiodarone"))
  expect_equal(cl("desethylamiodarone", physiology = c(renal = 0.1)),
               cl("desethylamiodarone"))
})

test_that("the amiodarone pair conserves mass at steady state, at any physiology (2026-12-17)", {
  # The end-to-end proof of the lift: with every bit of the parent's clearance
  # going to the metabolite, the metabolite must be ELIMINATED at exactly the
  # rate the parent is GIVEN, whatever the sliders say.  Before applyPhysiology()
  # scaled kFormation it was eliminated at dose x v1Factor / clFactor, so at
  # liver x0.5 the patient formed about 762 mg/day of desethylamiodarone from a
  # 400 mg/day dose.  Four thousand days because the terminal half-life is 55
  # days and doubles when the liver is halved.
  doses <- data.frame(Drug = "amiodarone", Time = 0, Dose = 400,
                      Units = "mg/day PO")
  events <- data.frame(Time = numeric(0), Event = character(0))
  steady <- function(physiology) {
    s <- simulateDrugsWithCovariates(doses, events, 70, 170, 35, "male",
                                     4000 * 1440, FALSE, physiology = physiology)
    at <- function(d) stats::approx(s[[d]]$wide$Time, s[[d]]$wide$Plasma,
                                    xout = 4000 * 1440)$y
    cl <- function(d) getDrugPK(d, 70, 170, 35, "male",
                                physiology = physiology)$PK[[1]]$cl1
    list(parent = at("amiodarone"), metabolite = at("desethylamiodarone"),
         parentOut = at("amiodarone") * cl("amiodarone") * 1440,
         metaboliteOut = at("desethylamiodarone") *
           cl("desethylamiodarone") * 1440)
  }
  for (p in list(NULL, c(liver = 0.5)))
  {
    ss <- steady(p)
    info <- if (is.null(p)) "normal" else "liver x0.5"
    expect_equal(ss$parentOut, 400, tolerance = 1e-3, info = info)
    expect_equal(ss$metaboliteOut, 400, tolerance = 1e-3, info = info)
  }
  # Halving the liver raises both, and the metabolite-to-parent ratio moves by
  # only the half per cent their two extraction ratios differ by
  normal <- steady(NULL); half <- steady(c(liver = 0.5))
  expect_gt(half$parent / normal$parent, 1.85)
  expect_gt(half$metabolite / normal$metabolite, 1.85)
  expect_equal(normal$metabolite / normal$parent, 0.9016, tolerance = 1e-3)
  expect_equal((half$metabolite / half$parent) /
                 (normal$metabolite / normal$parent), 1, tolerance = 0.01)
})

test_that("the fluoxetine pair falls with the liver, the direction cirrhosis measured (2026-12-17)", {
  # Han fixed FM at 1, so every milligram of fluoxetine cleared becomes a
  # milligram of norfluoxetine: kFormation is the parent's own k10, which is
  # what metaboliteScalable() admits and what lets the pair take rows.
  X <- fluoxetine(70, 170, 35, "male")
  expect_true(metaboliteScalable(X))
  expect_false(physiologyUnsupported(X))
  expect_equal(X$metabolite$kFormation, X$PK[[1]]$cl1 / X$PK[[1]]$v1,
               tolerance = 1e-12)
  expect_equal(X$metabolite$mwRatio, 1)

  # Both rows: wholly hepatic, low extraction, computed at the reference man
  for (d in c("fluoxetine", "norfluoxetine"))
  {
    row <- physiologyRow(d)
    expect_false(is.null(row), info = d)
    expect_equal(row$fraction_renal, 0, info = d)
    expect_equal(row$fraction_hepatic, 1, info = d)
    expect_equal(row$verification, "read_full_text", info = d)
    s <- getDrugPK(d, 70, 170, 35, "male")$PK[[1]]
    expect_equal(round(computedExtractionRatio(1, s$cl1, 1), 3),
                 row$extraction_ratio, info = d)
  }
  expect_equal(physiologyRow("fluoxetine")$extraction_ratio, 0.036)
  expect_equal(physiologyRow("norfluoxetine")$extraction_ratio, 0.039)

  # The invariant the lift rests on, after the sliders have moved it
  p <- checkPhysiology(c(liver = 0.5, cardiac = 0.7))
  Y <- applyPhysiology(X, physiologyRow("fluoxetine"), p)
  expect_equal(Y$metabolite$kFormation, Y$PK[[1]]$cl1 / Y$PK[[1]]$v1,
               tolerance = 1e-10)
  expect_equal(Y$metabolite$kFormation / X$metabolite$kFormation,
               physiologyClearanceFactor(physiologyRow("fluoxetine"), p) /
                 0.7 ^ PHYSIOLOGY_V1_CARDIAC_EXPONENT, tolerance = 1e-10)

  cl <- function(d, ...) getDrugPK(d, 70, 170, 35, "male", ...)$PK[[1]]$cl1
  half <- checkPhysiology(c(liver = 0.5))
  # THE DIRECTION THE LABEL MEASURED.  Prozac 12.4, Liver Disease: in
  # cirrhosis fluoxetine's half-life is prolonged to a mean of 7.6 days
  # against 2 to 3, and norfluoxetine's elimination is delayed to 12 days
  # against 7 to 9.  So both clearances fall; and because all of the parent's
  # clearance forms the metabolite, the steady-state concentrations are dose
  # rate / CL and dose rate / CLm, so both rise -- which is what the label
  # says happens, and what the two rows together give.
  expect_lt(cl("fluoxetine", physiology = half), cl("fluoxetine"))
  expect_lt(cl("norfluoxetine", physiology = half), cl("norfluoxetine"))
  expect_equal(cl("fluoxetine", physiology = half) / cl("fluoxetine"),
               hepaticClearanceFactor(0.036, 1, 0.5), tolerance = 1e-10)
  expect_equal(cl("norfluoxetine", physiology = half) / cl("norfluoxetine"),
               hepaticClearanceFactor(0.039, 1, 0.5), tolerance = 1e-10)

  # NOT "they always move the same way", which is the claim the amiodarone
  # pair had to withdraw (CodeRabbit on PR 1357): the extraction ratios are
  # 0.036 and 0.039, so the two factors coincide only on the cardiac == liver
  # line and straddle 1 in a thin band about it.  What is true over the whole
  # slider range is that they stay within 6.6% of each other.
  corners <- expand.grid(cardiac = c(PHYSIOLOGY_MIN, 0.5, 1, 2, PHYSIOLOGY_MAX),
                         liver   = c(PHYSIOLOGY_MIN, 0.5, 1, 2, PHYSIOLOGY_MAX))
  moved <- mapply(function(q, l)
    hepaticClearanceFactor(0.036, q, l) / hepaticClearanceFactor(0.039, q, l),
    corners$cardiac, corners$liver)
  expect_equal(max(abs(moved - 1)), 0.06507, tolerance = 1e-3)
  expect_lt(min(moved), 1)                       # 0.99692
  qs <- seq(PHYSIOLOGY_MIN, PHYSIOLOGY_MAX, length.out = 50)
  expect_equal(hepaticClearanceFactor(0.036, qs, qs),
               hepaticClearanceFactor(0.039, qs, qs), tolerance = 1e-12)

  # Neither the kidney slider nor the gut's moves either clearance: on
  # dialysis the label reports both concentrations comparable with normal
  # renal function, which fraction_renal 0 reproduces exactly
  for (f in list(c(renal = 0.1), c(gi = 0.1)))
  {
    expect_equal(cl("fluoxetine", physiology = f), cl("fluoxetine"))
    expect_equal(cl("norfluoxetine", physiology = f), cl("norfluoxetine"))
  }
})

test_that("the lift admits only the whole-k10 structure, and changes nothing else (2026-12-17)", {
  # Every model the narrowing newly admits, and none of them has a row, so
  # none of their curves moved: a drug is scaled only when it has BOTH
  whole <- c("amiodarone", "aripiprazole", "capecitabine", "cisplatin",
             "doxorubicin", "doxorubicinJoerger", "fluoxetine", "irinotecan",
             "oseltamivir", "pethidine", "risperidone", "tenofovirAlafenamide")
  # The ones that have since been given one, each in its own pull request:
  # amiodarone with the lift (#1357), fluoxetine on the Prozac label (#1368)
  written <- c("amiodarone", "fluoxetine")
  for (d in whole)
  {
    X <- get(d, envir = asNamespace("stanpumpR"))(70, 170, 35, "male")
    expect_true(metaboliteScalable(X), info = d)
    expect_equal(!is.null(physiologyRow(d)), d %in% written, info = d)
  }
  # A partial fraction metabolised, a presystemic share, a direct share and a
  # transit compartment each stay refused
  for (d in c("bupropion", "clopidogrel", "gemcitabine", "clozapine",
              "spironolactone", "remdesivir", "venlafaxine", "aspirin",
              "doxorubicinLiposomal", "lidocaine", "ropivacaine", "losartan"))
    expect_false(metaboliteScalable(get(d, envir = asNamespace("stanpumpR"))(
      70, 170, 35, "male")), info = d)
  # And a model with no metabolite at all is not "scalable": the predicate
  # answers the link, not the drug
  expect_false(metaboliteScalable(propofol(70, 170, 35, "male")))
  # It answers the model as built for THIS patient: cisplatin carries a
  # pregnancy term in its formation rate constant, so it is the whole k10 for
  # everyone but a pregnant patient.  Harmless while it has no row, and the
  # reason metaboliteScalable()'s comment warns whoever gives it one.
  expect_true(metaboliteScalable(cisplatin(70, 170, 35, "female")))
  expect_false(metaboliteScalable(cisplatin(70, 170, 35, "female",
                                            pregnant = TRUE)))
})

test_that("fever reaches 38 C, one degree extrapolated, and no further", {
  # Shafer, 2026-11-25 (Gemini's gas-engine audit, C-03): the top is 38 C,
  # where thermal stress starts; the relations are extended one degree.
  expect_equal(PHYSIOLOGY_TEMPERATURE_MAX, 38)
  expect_equal(checkBodyTemperature(38), 38)
  expect_error(checkBodyTemperature(38.5), "38 C")
  expect_equal(bodyTemperatureFromInput(38), 38)
  expect_equal(bodyTemperatureFromInput(41), 38)
  # Elimination capacity rises 6.8% (1 / (1 - 0.0637)) at 38 C
  ph <- PHYSIOLOGY_DEFAULT
  ph[["temperature"]] <- 38
  expect_equal(physiologyTemperatureFactor(ph), 1 / (1 - 0.0637))
  # The volatile agents dissolve less and need more
  p37 <- gasPropertiesAt(37)
  p38 <- gasPropertiesAt(38)
  sevo <- p38$gas == "sevoflurane"
  expect_equal(p38$lambda_blood[sevo], p37$lambda_blood[sevo] * exp(-0.0295))
  expect_equal(gasMacTemperatureFactor(38), (38 - 1.203 / 0.0784) / (37 - 1.203 / 0.0784))
  expect_gt(gasMacTemperatureFactor(38, "nitrousOxide"), 1)
  # A physiology event records it and reads it back
  s <- physiologyEventEncode(c(temperature = 38))
  expect_equal(s, "temperature=38")
  expect_equal(physiologyEventDecode(s)[["temperature"]], 38)
  expect_null(physiologyEventDecode("temperature=38.5"))
  # The gas engine runs at 38 C, the end-tidal rising a little faster
  dt <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(2, 3, 3, 6))
  at <- function(T) {
    r <- simulateGases(dt, weight = 70, age = 40, maximum = 10, temperature = T)$results
    x <- r[r$Drug == "sevoflurane" & r$Site == "Alveolar", ]
    stats::approx(x$Time, x$Y, 2)$y
  }
  expect_gt(at(38), at(37))
  # The slider's tip says why it stops there
  tip <- gsub("\\s+", " ", as.character(physiologyPanel()))
  expect_match(tip, "enzymatic action starts to fail, which cannot be extrapolated", fixed = TRUE)
})

test_that("the help table gives the rest as its own computed column (2026-12-25)", {
  # Steven L. Shafer, 2026-12-25: "Add the remainder column to the help table."
  md <- strsplit(helpPhysiologyTableMarkdown(), "\n")[[1]]
  expect_match(md[1], "| Renal share | Hepatic share | The rest | Extraction ratio |",
               fixed = TRUE)
  # Every row has the header's number of columns
  pipes <- vapply(md[grepl("^\\|", md)],
                  function(l) lengths(regmatches(l, gregexpr("|", l, fixed = TRUE))),
                  integer(1))
  expect_equal(length(unique(pipes)), 1L)

  tab <- physiologyTable()
  cellOf <- function(drug, n) {
    row <- md[grepl(paste0("[", drug, "](help:drugs/"), md, fixed = TRUE)]
    expect_length(row, 1L)
    trimws(strsplit(row, "|", fixed = TRUE)[[1]][n + 1L])
  }

  # It is 1 - renal - hepatic, never a stored fourth number, so it cannot
  # disagree with the two shares the sliders actually use
  for (d in c("remifentanil", "cisatracurium", "mannitol", "piperacillin",
              "propofol", "oxymorphone", "labetalol", "daunorubicin")) {
    r <- tab[tab$drug == d, ]
    # trimws because formatC right-justifies: formatC(1, digits = 2,
    # format = "fg") is "  1", and the markdown cell is read trimmed
    expect_equal(cellOf(d, 4),
                 trimws(formatC(1 - r$fraction_renal - r$fraction_hepatic,
                                digits = 2, format = "fg")),
                 info = d)
  }

  # remifentanil's clearance is wholly in the rest, which is the row the
  # column exists for: before it, two zeros were all a reader saw
  expect_equal(cellOf("remifentanil", 4), "1")
  # alfentanil's 1 - 0.003 - 0.997 is -1.1e-16 in binary: it must print as 0
  expect_equal(cellOf("alfentanil", 4), "0")
  # A row with no shares read yet leaves the cell em-dashed, not "NA".  Checked
  # on a MOCKED row, because every row of the table has both shares today, so a
  # loop over the real pending rows asserts nothing at all while looking like
  # coverage -- Devin's browser QA of this PR found there was no pending row to
  # exercise (2026-12-25).  The loop is kept for the day there is one, and the
  # count is deliberately not pinned: a new pending row is expected work, not a
  # regression, and must not redden this test.
  for (d in tab$drug[is.na(tab$fraction_renal) | is.na(tab$fraction_hepatic)])
    expect_equal(cellOf(d, 4), "\u2014", info = d)
  one <- tab[tab$drug == "propofol", ]
  one$fraction_renal <- NA_real_
  one$fraction_hepatic <- NA_real_
  mocked <- with_mocked_bindings(
    strsplit(helpPhysiologyTableMarkdown(), "\n")[[1]],
    physiologyTable = function() one
  )
  rest <- trimws(strsplit(mocked[3], "|", fixed = TRUE)[[1]][5])
  expect_equal(rest, "\u2014")

  # A source a row does not have is left out of Sources, not printed as "NA"
  expect_false(any(grepl("; NA;", md, fixed = TRUE) |
                   grepl("; NA |", md, fixed = TRUE)))

  # The page defines the rest as the share no organ slider changes, and does
  # not claim it is always outside the liver and kidneys: piperacillin's is
  # biliary (and mannitol's, until its renal share became 1 on 2026-12-26,
  # left in the urine later)
  page <- paste(readLines(system.file("app-help", "models", "physiology.md",
                                      package = "stanpumpR")), collapse = " ")
  expect_match(page, "the share no organ slider changes", fixed = TRUE)
  expect_false(grepl("The rest is elimination outside the liver", page, fixed = TRUE))
})

test_that("the pulmonary hypertension rows (2026-12-25)", {
  # The group was chosen for READABLE EVIDENCE, not coherence: its labels are
  # modern PLR documents with quantitative mass-balance sections, where the
  # corticosteroid labels (the other 0%-covered group of this size) carry no
  # pharmacokinetics at all.
  cl <- function(d, ...) {
    getDrugPK(d, weight = 70, height = 170, age = 35, sex = "male",
              ...)$PK[[1]]$cl1
  }

  # Four applied rows.  Each extraction ratio is computed, so the table test
  # above already holds it to the model's own clearance; these pin the shares
  # and the behaviour they are supposed to produce.
  expect_equal(physiologyRow("treprostinil")$fraction_renal, 0.04)
  expect_equal(physiologyRow("treprostinil")$fraction_hepatic, 0.96)
  expect_equal(physiologyRow("bosentan")$fraction_renal, 0.03)
  expect_equal(physiologyRow("bosentan")$blood_plasma_ratio, 0.55)
  expect_equal(physiologyRow("ambrisentan")$fraction_renal, 0)
  expect_equal(physiologyRow("sildenafil")$fraction_renal, 0)

  for (d in c("treprostinil", "bosentan", "ambrisentan", "sildenafil"))
  {
    r <- physiologyRow(d)
    base <- cl(d)
    # The renal slider moves the drug by exactly its renal share
    expect_equal(cl(d, physiology = c(renal = 0.5)) / base,
                 r$fraction_renal * 0.5 + (1 - r$fraction_renal),
                 tolerance = 1e-6, info = d)
    # and every one of them answers the liver slider and body temperature
    expect_lt(cl(d, physiology = c(liver = 0.5)), base)
    expect_lt(cl(d, physiology = c(temperature = 32)), base)
  }

  # Body temperature scales enzyme CAPACITY and never blood flow, so the
  # well-stirred model ATTENUATES it: a drug's clearance falls by less than
  # the raw factor, by more the higher its extraction ratio.  Pinning the
  # ordering is a test of that physics, where the equality this replaced
  # (ratio == the raw factor) was simply wrong and failed on all four.
  raw <- physiologyTemperatureFactor(c(temperature = 32))
  cold <- vapply(c("ambrisentan", "bosentan", "treprostinil", "sildenafil"),
                 function(d) cl(d, physiology = c(temperature = 32)) / cl(d),
                 numeric(1))
  E <- vapply(names(cold), function(d) physiologyRow(d)$extraction_ratio,
              numeric(1))
  expect_equal(order(E), seq_along(E))              # the four are in E order
  expect_true(all(cold >= raw))                     # never more than the raw fall
  expect_equal(order(cold), seq_along(cold))        # attenuation rises with E
  # ambrisentan's extraction is negligible, so it nearly IS the raw factor
  expect_lt(cold[["ambrisentan"]] - raw, 0.005)

  # ambrisentan's extraction ratio is 0.012, so the well-stirred factor is
  # within half a per cent of liver function itself -- which is the whole
  # reason its row is written on the amiodarone pattern (E an upper bound
  # from CL/F) rather than the cladribine pattern (hepatic share 0, slider
  # inert): at this extraction the bound cannot mislead.
  expect_lt(abs(cl("ambrisentan", physiology = c(liver = 0.5)) /
                  cl("ambrisentan") - 0.5), 0.005)

  # sildenafil is the group's only absolute clearance AND absolute oral F, so
  # it is the only oral_first_pass TRUE row here.  Less liver function leaves
  # more of an oral dose, and F never passes 1.
  expect_true(physiologyRow("sildenafil")$oral_first_pass)
  f <- function(l) getDrugPK("sildenafil", weight = 70, height = 170, age = 35,
                             sex = "male",
                             physiology = c(liver = l))$PK[[1]]$bioavailability_PO
  expect_gt(f(0.1), f(1))
  expect_lt(f(10), f(1))
  expect_lte(f(0.1), 1)

  # riociguat and tadalafil were pending_verification when this group was
  # written on 2026-12-25 and were applied on 2026-12-26, once Shafer supplied
  # Frey 2016 and Forgue 2007.  Each resolved the opposite way to the guess the
  # held row recorded, which is why neither was written from the label alone.
  tab <- physiologyTable()

  # riociguat: the label's 40% of urinary total radioactivity was unreadable as
  # a renal share, and the mass-balance figure both it and Frey quote,
  # "33%-45% of the administered parent drug", ends "as unchanged riociguat OR
  # M1" -- parent PLUS active metabolite.  Frey's Table 3 separates them and
  # gives the parent's own renal clearance, 0.306 L/h against CL/F 4.07, so
  # with F about 0.94 the renal share is 0.08 and not something near 0.40.
  expect_equal(physiologyRow("riociguat")$fraction_renal, 0.08)
  expect_equal(physiologyRow("riociguat")$fraction_hepatic, 0.92)
  expect_match(tab$notes[tab$drug == "riociguat"], "OR M1", fixed = TRUE)

  # tadalafil was held on a CONTRADICTION -- renal impairment roughly doubling
  # exposure while hepatic impairment left it unchanged -- and Forgue 2007
  # resolves it IN FAVOUR of a hepatic share of 1: tadalafil "has negligible
  # renal clearance", its urinary material is "nearly entirely metabolites",
  # and the renal effect is "diminished intrinsic clearance by CYP3A4", a
  # uraemic reduction of HEPATIC clearance.  So the held row's own reasoning
  # was wrong, and the row the evidence supports is the one it refused to
  # write.
  expect_equal(physiologyRow("tadalafil")$fraction_renal, 0)
  expect_equal(physiologyRow("tadalafil")$fraction_hepatic, 1)
  expect_match(tab$notes[tab$drug == "tadalafil"], "RESOLVED", fixed = TRUE)

  for (d in c("riociguat", "tadalafil"))
  {
    r <- physiologyRow(d)
    base <- cl(d)
    # the renal slider moves each by exactly its renal share, so riociguat by
    # 4% at half renal function and tadalafil not at all
    expect_equal(cl(d, physiology = c(renal = 0.5)) / base,
                 r$fraction_renal * 0.5 + (1 - r$fraction_renal),
                 tolerance = 1e-6, info = d)
    expect_lt(cl(d, physiology = c(liver = 0.5)), base)
    expect_lt(cl(d, physiology = c(temperature = 32)), base)
  }

  # Of the eight drugs in the group, two can take no row at all: a row on a
  # model physiologyUnsupported() refuses makes getDrugPK() STOP once the
  # sliders are off normal, so this is a guard against a later session adding
  # one from the label alone.  selexipag forms ACT-333679 at a formation rate
  # that is not the parent's whole k10; macitentan is on the saturable engine.
  for (d in c("selexipag", "macitentan"))
  {
    expect_null(physiologyRow(d), info = d)
    expect_false(d %in% tab$drug, info = d)
    X <- get(d, envir = asNamespace("stanpumpR"))(70, 170, 35, "male")
    expect_true(physiologyUnsupported(X), info = d)
  }

  # Every row of the table is applied again, so the help table's em-dash column
  # has no real row to exercise -- which is exactly why the em-dash is pinned
  # on a MOCKED row in the test above ("the help table gives the rest as its
  # own computed column").  A loop over the real pending rows asserts nothing
  # whenever there happen to be none, and the table has gone from none to two
  # and back to none inside two days.  The count is deliberately NOT asserted
  # here either: a new pending row is expected work, not a regression.
})
