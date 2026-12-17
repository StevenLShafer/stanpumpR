# Kcentra, four-factor prothrombin complex concentrate (R/prothrombinComplex.R,
# R/drugs_factorII.R, _factorVII, _factorIX, _factorX): Ostermann 2007's
# medians in healthy volunteers.  Drafted by Claude Code, 2026-11-29.

noEvents <- data.frame(Time = numeric(0), Event = character(0))
factors <- c("factorII", "factorVII", "factorIX", "factorX")

# the exponents of a two-compartment model in mL/kg and mL/kg/h
twoExponents <- function(cl, v1, q, v2) {
  k10 <- cl / v1; k12 <- q / v1; k21 <- q / v2
  s <- k10 + k12 + k21
  c((s + sqrt(s^2 - 4 * k10 * k21)) / 2, (s - sqrt(s^2 - 4 * k10 * k21)) / 2)
}

test_that("Kcentra's composition is Ostermann's Table 1, in both places", {
  shares <- COMBINATION_PRODUCTS$Kcentra$shares
  expect_equal(shares, PCC_COMPOSITION / PCC_COMPOSITION[["factorIX"]])
  expect_equal(round(unname(shares), 3), c(1.073, 0.561, 1, 1.401))
  expect_setequal(combinationComponents("Kcentra"), factors)
})

test_that("factors II and VII close two compartments on Table 2's medians", {
  for (f in c("factorII", "factorVII")) {
    m <- PCC_FACTOR_MEDIANS[[f]]
    s <- twoCompartmentFromTerminal(100 / m$ivr, m$vss, m$cl, m$halfLife)
    e <- twoExponents(s$cl, s$v1, s$q, s$v2)
    expect_equal(log(2) / min(e), m$halfLife, tolerance = 1e-10)
    expect_equal(s$v1 + s$v2, m$vss)
    expect_equal(s$v1, 100 / m$ivr)
  }
  s <- with(PCC_FACTOR_MEDIANS$factorII, twoCompartmentFromTerminal(100 / ivr, vss, cl, halfLife))
  expect_equal(round(c(s$v1, s$v2, s$q), 2), c(47.39, 23.61, 0.79))
})

test_that("factors IX and X cannot close two compartments and are one", {
  for (f in c("factorIX", "factorX")) {
    m <- PCC_FACTOR_MEDIANS[[f]]
    # the printed terminal half-life is shorter than ln2 Vss/CL
    expect_lt(m$halfLife, log(2) * m$vss / m$cl)
    expect_error(twoCompartmentFromTerminal(100 / m$ivr, m$vss, m$cl, m$halfLife))
  }
  p <- factorIX(74.5, 175, 41, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(p$cl2, 0)
  expect_equal(p$v1, 0.0924 * 74.5)
  expect_equal(p$cl1 * 60 * 1000 / 74.5, 3.63)
})

test_that("with the switch off every parameter is per kg of total weight", {
  p <- factorII(80, 175, 30, "male", adjustToFFM = FALSE)$PK$default
  s <- with(PCC_FACTOR_MEDIANS$factorII, twoCompartmentFromTerminal(100 / ivr, vss, cl, halfLife))
  expect_equal(p$v1, s$v1 / 1000 * 80)
  expect_equal(p$v2, s$v2 / 1000 * 80)
  expect_equal(p$cl1 * 60 * 1000 / 80, 0.97)
  expect_equal(p$cl2 * 60 * 1000 / 80, s$q)
})

test_that("with the switch on the cohort's typical patient takes the published values", {
  cohort <- do.call(cohortSizeFactors, PCC_COHORT)
  for (sex in c("male", "female")) {
    size <- pkSizeFactors(95, 160, 72, sex, TRUE, cohort = cohort)
    p <- factorX(95, 160, 72, sex)$PK$default
    expect_equal(p$v1, 0.0561 * 74.5 * size$volume)
    expect_equal(p$cl1 * 60 * 1000, 1.25 * 74.5 * size$clearance)
  }
  expect_equal_rounded(c(v1 = 2.88772, v2 = 0.0454527, cl1 = 0.00838133, cl2 = 0.000210889),
                       unlist(factorVII(95, 160, 72, "female")$PK$default[c("v1", "v2", "cl1", "cl2")]))
})

test_that("a blank baseline is 100 IU/dL and an entered one is used", {
  for (f in factors) expect_equal(get(f)(70, 170, 35, "male")$endogenousActivity, 100)
  expect_equal(factorVII(70, 170, 35, "male", factorVIIBaseline = 12)$endogenousActivity, 12)
  for (f in factors)
    expect_true(paste0(sub("factor", "factor", f), "Baseline") %in%
                  names(formals(get(f))))
  expect_setequal(patientFieldReaders("factorIIBaseline"), "factorII")
  expect_setequal(patientFieldReaders("factorVIIBaseline"), "factorVII")
  expect_setequal(patientFieldReaders("factorXBaseline"), "factorX")
})

test_that("50 IU/kg of Kcentra raises each factor above its baseline", {
  dt <- data.frame(Drug = "Kcentra", Time = 0, Dose = 50, Units = "IU/kg")
  o <- simulateDrugsWithCovariates(dt, noEvents, 74.5, 175, 41, "male", 6 * 1440, FALSE,
                                   adjustToFFM = FALSE)
  rise <- vapply(factors, function(f) o[[f]]$wide$Plasma[o[[f]]$wide$Time == 0][1] - 100,
                 numeric(1))
  # each factor's dose is its own IU, 50 IU/kg x its share, into V1
  shares <- COMBINATION_PRODUCTS$Kcentra$shares
  v1 <- c(factorII = 100 / 2.11, factorVII = 100 / 2.43, factorIX = 92.4, factorX = 56.1)
  expect_equal(unname(rise), unname(50 * shares[factors] * 100 / v1[factors]), tolerance = 1e-6)
  # factor VII, the shortest half-life, falls first; factor II stays raised longest
  at <- function(f, t) approx(o[[f]]$wide$Time, o[[f]]$wide$Plasma, t)$y - 100
  expect_lt(at("factorVII", 1440) / rise[["factorVII"]], at("factorII", 1440) / rise[["factorII"]])
  expect_gt(at("factorII", 5 * 1440), 0.1 * rise[["factorII"]])
  # with the patient's own levels entered, each curve starts from them
  o2 <- simulateDrugsWithCovariates(dt, noEvents, 74.5, 175, 41, "male", 600, FALSE,
                                    adjustToFFM = FALSE,
                                    factorBaselines = list(factorIIBaseline = 20, factorVIIBaseline = 10,
                                                           factorIXBaseline = 30, factorXBaseline = 15))
  base <- c(factorII = 20, factorVII = 10, factorIX = 30, factorX = 15)
  for (f in factors)
    expect_equal(o2[[f]]$wide$Plasma[o2[[f]]$wide$Time == 0][1] - base[[f]], rise[[f]], tolerance = 1e-8)
})

test_that("Kcentra is dosed in units of factor IX only", {
  expect_true(all(combinationUnitOk("Kcentra", c("IU/kg", "IU", "IU/kg/hr", "IU/hr"))))
  expect_false(any(combinationUnitOk("Kcentra", c("mg", "mg/kg", "tablet PO"))))
  dt <- data.frame(Drug = "Kcentra", Time = 0, Dose = 25, Units = "mg/kg")
  expect_error(expandCombinationProducts(dt), "units of factor IX")
})

test_that("the library rows: a product with a Category, four components without", {
  dd <- getDrugDefaultsGlobal()
  k <- dd[dd$Drug == "Kcentra", ]
  expect_equal(k$Category, "Hemostasis and reversal")
  expect_setequal(unlist(k$Units), c("IU/kg", "IU", "IU/kg/hr", "IU/hr"))
  for (f in factors) {
    r <- dd[dd$Drug == f, ]
    expect_equal(r$Concentration.Units, "IUdL")
    expect_true(is.na(r$Category) || r$Category == "")
  }
})
