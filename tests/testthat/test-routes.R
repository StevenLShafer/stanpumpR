test_that("doseRoute() reads the route from the units suffix", {
  expect_equal(doseRoute(c("mg", "mg/kg", "mcg/kg/min", "mg/hr")), rep("IV", 4))
  expect_equal(doseRoute(c("mg PO", "mg/kg PO", "mg IM", "mg/kg IM", "mg IN")),
               c("PO", "PO", "IM", "IM", "IN"))
  expect_equal(doseRoute(c(tciUnits, gasUnits)), rep("IV", length(c(tciUnits, gasUnits))))
  expect_equal(doseRoute(character(0)), character(0))
  expect_equal(doseRoute(factor("mg PO")), "PO")
  expect_equal(doseRoute(NA_character_), "IV")
})

test_that("doseRoute() reads the route when a qualifier follows it", {
  # Scheduled doses add a frequency after the route ("mg PO bid").
  expect_equal(doseRoute(c("mg PO bid", "mg/kg IM qid", "mg IN tid", "mg tid", "mg/kg qd")),
               c("PO", "IM", "IN", "IV", "IV"))
  expect_equal(groupUnitsByRoute(c("mg", "mg PO", "mg PO bid", "mg bid", "mg IM", "mg IM qid")),
               c("mg", "mg bid", "mg PO", "mg PO bid", "mg IM", "mg IM qid"))
})

test_that("doseRoute() agrees with every unit the app offers", {
  expect_true(all(doseRoute(c(bolusUnits, infusionUnits)) == ROUTE_IV))
  expect_true(all(doseRoute(poUnits) == ROUTE_PO))
  expect_true(all(doseRoute(imUnits) == ROUTE_IM))
  expect_true(all(doseRoute(inUnits) == ROUTE_IN))
  expect_true(all(doseRoute(slUnits) == ROUTE_SL))
  expect_true(all(doseRoute(raUnits) == ROUTE_RA))

  dd <- getDrugDefaultsGlobal()
  units <- unique(unlist(dd$Units))
  # The substring tests simCpCe() used before doseRoute(), with RA (regional
  # anesthesia, 2026-10-10), SC (subcutaneous, 2026-10-17) and TD
  # (transdermal, 2026-11-13) added
  old <- ifelse(grepl("PO", units), "PO",
                ifelse(grepl("IM", units), "IM",
                       ifelse(grepl("IN", units), "IN",
                              ifelse(grepl("SL", units), "SL",
                                     ifelse(grepl("RA", units), "RA",
                                            ifelse(grepl("SC", units), "SC",
                                                   ifelse(grepl(" TD", units), "TD", "IV")))))))
  expect_equal(doseRoute(units), old)
})

test_that("the constant-rate oral unit is oral by route and a rate by kind", {
  # "mg/day PO" (poRateUnits; R/drugs_amiodarone.R).  (Claude Code,
  # 2026-10-07.)
  expect_true(all(doseRoute(poRateUnits) == ROUTE_PO))
  expect_true(all(isRateUnit(poRateUnits)))
  expect_true(all(poRateUnits %in% allUnits))
  expect_false(any(poRateUnits %in% c(infusionUnits, poUnits, scheduledUnits)))
  expect_true(all(isRateUnit(infusionUnits)))
  expect_false(any(isRateUnit(c(bolusUnits, poUnits, imUnits, inUnits, raUnits, tciUnits,
                                scheduledUnits, "%"))))
  expect_equal(isRateUnit(factor("mg/hr")), TRUE)
})

test_that("every unit offered before the oral rate keeps its exact classification", {
  # simCpCe() classified a row by substrings until 2026-10-07: a bolus was an
  # intravenous unit with neither "min" nor "hr" in it, and every PO, IM or
  # IN unit was an extravascular dose.  It now asks isRateUnit(), so that
  # "mg/day PO" can be a rate; for every other unit the answer must be the
  # one it always was.
  # The rate units that arrived later (the oral daily rate, the continuous
  # RA infusion, the insulin pump, the enteral infusion of levodopa gel) are
  # rates by design and are left out.
  # So are the infusions written per day (mg/kg/day, mg/m2/day; 2026-11-23).
  later <- c(poRateUnits, raRateUnits, insulinRateUnits, enteralRateUnits, tdRateUnits,
             "mg/kg/day", "mg/m2/day")
  units <- unique(c(setdiff(allUnits, later), gasUnits, tciUnits, scheduledUnits,
                    unlist(getDrugDefaultsGlobal()$Units)))
  units <- setdiff(units, later)
  # Theophylline's aminophylline units (2026-11-12) were never classified by
  # the substring rule, which reads the "min" in the salt's name as a rate;
  # isRateUnit() is checked on them below.
  units <- setdiff(units, aminophyllineUnits)
  # The finite-infusion units ("mg over 30 min" and the scheduled "mg over 30
  # min qd"; 2026-12-24) carry "min" in their name but are not rates
  # (expandFiniteInfusions() rewrites them to a rate pair before the engine
  # classifies the row); isRateUnit() reads FALSE for them, which
  # test-finite-infusion.R checks.
  units <- units[!grepl(" over [0-9.]+ min", units)]
  route <- doseRoute(units)
  oldBolus <- route == ROUTE_IV & !(grepl("min", units) | grepl("hr", units))
  newBolus <- route == ROUTE_IV & !isRateUnit(units)
  expect_equal(newBolus, oldBolus)
  expect_false(any(isRateUnit(units[route != ROUTE_IV])))
  expect_equal(isRateUnit(aminophyllineUnits), c(FALSE, FALSE, TRUE, TRUE))
})

test_that("doseRoute() reads the route ahead of a dosing frequency", {
  expect_equal(doseRoute(c("mg bid", "mg/kg PO qd", "mg IM tid", "mcg IN qid")),
               c("IV", "PO", "IM", "IN"))
  expect_true(all(doseRoute(scheduledUnits) ==
                    doseRoute(scheduleBaseUnit(scheduledUnits))))
})

test_that("groupUnitsByRoute() orders IV, PO, IM, IN and keeps order within a route", {
  units <- c("mg", "mg PO", "mg IN", "mg/kg", "mg IM", "Plasma target", "mg/kg PO")
  expect_equal(groupUnitsByRoute(units),
               c("mg", "mg/kg", "Plasma target", "mg PO", "mg/kg PO", "mg IM", "mg IN"))
})

test_that("the drug defaults list each drug's units grouped by route, with none lost", {
  raw <- getDrugDefaultsGlobal(expand = FALSE)
  dd <- getDrugDefaultsGlobal()
  for (i in seq_len(nrow(dd))) {
    units <- dd$Units[[i]]
    expect_setequal(units, strsplit(raw$Units[i], ",")[[1]])
    expect_false(is.unsorted(match(doseRoute(units), DOSE_ROUTES)), label = dd$Drug[i])
  }
  hydromorphone <- dd$Units[[which(dd$Drug == "hydromorphone")]]
  unscheduled <- hydromorphone[!isScheduledUnit(hydromorphone)]
  expect_equal(unscheduled[doseRoute(unscheduled) != ROUTE_IV],
               c("mg PO", "mg PO liquid", "mg/kg PO liquid", "mg IM", "mg IN"))
  # Every route but sublingual, regional anesthesia and subcutaneous, which
  # hydromorphone does not offer
  expect_equal(unique(doseRoute(hydromorphone)),
               setdiff(DOSE_ROUTES, c(ROUTE_SL, ROUTE_RA, ROUTE_SC, ROUTE_TD)))
  lidocaine <- dd$Units[[which(dd$Drug == "lidocaine")]]
  expect_equal(unique(doseRoute(lidocaine)), c(ROUTE_IV, ROUTE_RA))
  expect_true(all(c("Plasma target", "Effect site target") %in%
                    hydromorphone[doseRoute(hydromorphone) == ROUTE_IV]))
})

test_that("sublingual units read as SL and list between oral and intramuscular", {
  # The sublingual route (buprenorphine), added 2026-10-10.
  expect_equal(doseRoute(c("mg SL", "mcg/kg SL", "mg SL bid", "mcg SL qid")), rep(ROUTE_SL, 4))
  expect_false(any(isRateUnit(slUnits)))
  expect_true(all(slUnits %in% allUnits))
  expect_true(all(paste(slUnits, "bid") %in% scheduledUnits))
  expect_true(all(nchar(scheduledUnits) <= MAX_UNIT_STRING_LENGTH))
  expect_equal(groupUnitsByRoute(c("mg IN", "mg SL", "mg", "mg IM", "mg PO")),
               c("mg", "mg PO", "mg SL", "mg IM", "mg IN"))
})

test_that("oralSaturationFraction() is the inhibitory Emax of Tran 2017", {
  # F = 1 - Imax x D / (ID50 + D); Tran reports 0.688, 0.627 and 0.471.
  tran <- list(Imax = 0.906, ID50 = 571)
  expect_equal(round(oralSaturationFraction(c(300, 400, 800), tran), 3),
               c(0.688, 0.627, 0.471))
  # Complete at a vanishingly small dose, 1 - Imax at a very large one.
  expect_equal(oralSaturationFraction(0, tran), 1)
  expect_equal(oralSaturationFraction(1e12, tran), 1 - 0.906, tolerance = 1e-8)
  # The hyperbolic Dmax / (D50 + D) is the case Imax = 1, scaled by Dmax / D50.
  hyper <- list(Imax = 1, ID50 = 1120)
  expect_equal(oralSaturationFraction(300, hyper) * 823 / 1120, 823 / (1120 + 300))
  # No block: every dose is absorbed as bioavailability_PO alone says.
  expect_equal(oralSaturationFraction(c(10, 1000), NULL), c(1, 1))
})

test_that("validateOralSaturation() refuses a block that could go negative", {
  expect_null(validateOralSaturation(NULL, "x"))
  ok <- list(Imax = 0.906, ID50 = 571)
  expect_identical(validateOralSaturation(ok, "x"), ok)
  expect_error(validateOralSaturation(list(Imax = 1.2, ID50 = 571), "x"), "Imax")
  expect_error(validateOralSaturation(list(Imax = 0.5, ID50 = 0), "x"), "ID50")
  expect_error(validateOralSaturation(list(Imax = 0.5), "x"), "ID50")
  expect_error(validateOralSaturation(c(Imax = 0.5, ID50 = 10), "x"), "x")
})

test_that("the rising and power forms give the fractions they declare", {
  # Rising: D / (D50 + D), the dose-dependent part of sertraline's single-dose
  # F(D) = 0.639 D / (15.5 + D) (Alhadab 2020)
  rising <- list(form = "rising", D50 = 15.5)
  expect_equal(oralSaturationFraction(c(50, 100, 200), rising),
               c(50 / 65.5, 100 / 115.5, 200 / 215.5))
  expect_equal(oralSaturationFraction(0, rising), 0)
  # Power: (D / Dref)^exponent, 1 at the reference dose (paroxetine, Kim 2015)
  power <- list(form = "power", exponent = 0.363, Dref = 25)
  expect_equal(oralSaturationFraction(c(12.5, 25, 50), power),
               c(0.5^0.363, 1, 2^0.363))
  # A dose of 0 keeps the formula under a positive exponent (0); only a
  # negative one, infinite there, is given 1 (test-ui-robustness.R)
  expect_equal(oralSaturationFraction(c(0, 25), power), c(0, 1))
  # The saturable form is the default, with or without the field
  expect_equal(oralSaturationFraction(300, list(form = "saturable", Imax = 0.906, ID50 = 571)),
               oralSaturationFraction(300, list(Imax = 0.906, ID50 = 571)))
})

test_that("validateOralSaturation() checks each form's own parameters", {
  ok <- list(form = "rising", D50 = 15.5)
  expect_identical(validateOralSaturation(ok, "x"), ok)
  expect_error(validateOralSaturation(list(form = "rising", D50 = 0), "x"), "D50")
  expect_error(validateOralSaturation(list(form = "rising"), "x"), "D50")
  ok <- list(form = "power", exponent = 0.363, Dref = 25)
  expect_identical(validateOralSaturation(ok, "x"), ok)
  expect_error(validateOralSaturation(list(form = "power", exponent = 0.363), "x"), "Dref")
  expect_error(validateOralSaturation(list(form = "power", Dref = 25), "x"), "exponent")
  expect_error(validateOralSaturation(list(form = "sigmoid", D50 = 1), "x"), "form")
})

test_that("only a drug that declares saturable absorption has it", {
  expect_equal(getDrugPK("gabapentin", 70, 170, 50, "male")$oralSaturation,
               list(Imax = 0.906, ID50 = 571))
  for (drug in c("oxycodone", "hydromorphone", "cefalexin"))
    expect_null(getDrugPK(drug, 70, 170, 50, "male")$oralSaturation, info = drug)
})

test_that("formulation units read as oral, with their formulation", {
  expect_true(all(doseRoute(poFormulationUnits) == ROUTE_PO))
  expect_equal(doseFormulation(c("mg PO tablet", "mg/kg PO liquid", "mg PO liquid bid",
                                 "mg PO", "mg", "mg IM")),
               c("tablet", "liquid", "liquid", NA, NA, NA))
  expect_false(any(isRateUnit(poFormulationUnits)))
  expect_true(all(poFormulationUnits %in% allUnits))
  expect_true(all(paste(poFormulationUnits, "bid") %in% scheduledUnits))
  expect_equal(scheduleBaseUnit("mg PO liquid qid"), "mg PO liquid")
})

test_that("a further oral formulation must be valid and share the default lag", {
  set <- getDrugPK("morphine", 70, 170, 40, "male")$PK$default
  # The helper reproduces getDrugPK()'s own oral coefficients.
  same <- oralCoefficients(set, set$ka_PO, set$bioavailability_PO)
  expect_equal(same, set[names(same)])
  expect_error(oralFormulationSet(set, list(ka_PO = 0.02, tlag_PO = 0), "x", "liquid"),
               "share the default oral lag")
  expect_error(oralFormulationSet(set, list(ka_PO = 0, tlag_PO = set$tlag_PO), "x", "liquid"),
               "ka_PO > 0")
  expect_error(oralFormulationSet(set, list(ka_PO = 0.02, tlag_PO = set$tlag_PO), "x", "syrup"),
               "not one of")
})

test_that("every unit any drug offers is one the dose table will accept", {
  # A drug whose CSV Units name a unit missing from allUnits simulates
  # correctly in every scripted test and then fails in the app with "Dose
  # table contains unknown dose units", because simulateDrugsWithCovariates()
  # does not go through validateDoseTableInput().  GHB's salt-named units
  # ("g PO oxybate") were added with exactly that gap, so this closes it for
  # every drug at once.  Claude Code, 2026-10-17.
  dd <- getDrugDefaultsGlobal(FALSE)
  accepted <- c(allUnits, gasUnits, tciUnits, scheduledUnits)
  tested <- 0L
  for (i in seq_len(nrow(dd))) {
    # A metabolite (desmetramadol, salicylate, norfluoxetine and the rest) is
    # never dosed directly, so its Units are NA and it offers nothing to check.
    if (is.na(dd$Units[i])) next
    units <- trimws(strsplit(dd$Units[i], ",")[[1]])
    units <- units[nzchar(units)]
    expect_true(all(units %in% accepted), info = dd$Drug[i])
    # the default unit must be one the drug actually offers
    if (!is.na(dd$Default.Units[i]) && nzchar(dd$Default.Units[i]))
      expect_true(dd$Default.Units[i] %in% units, info = dd$Drug[i])
    tested <- tested + 1L
  }
  # guard against the loop silently testing nothing
  expect_gt(tested, 100)
})

test_that("the reduction and exponential forms, and the hold above D50", {
  # Apixaban's stage 2 relative F (Cirincione 2018): 1 at and below 2.5 mg,
  # 1 - I50 at 50 mg, held there above it rather than falling through zero.
  reduction <- list(form = "reduction", I50 = 0.42, D0 = 2.5, D50 = 50, exponent = 0.857)
  expect_equal(oralSaturationFraction(c(0, 2.5), reduction), c(1, 1))
  expect_equal(oralSaturationFraction(50, reduction), 0.58)
  expect_equal(oralSaturationFraction(10, reduction),
               1 - 0.42 * (7.5 / 47.5)^0.857)
  expect_equal(oralSaturationFraction(c(100, 200, 1e6), reduction), rep(0.58, 3))
  # Rivaroxaban's exponential form (Willmann 2018): Fmax at a small dose,
  # halfway to Fmin at D50, Fmin in the limit; may exceed 1.
  expo <- list(form = "exponential", Fmin = 0.59, Fmax = 1.25, D50 = 14.4)
  expect_equal(oralSaturationFraction(0, expo), 1.25)
  expect_equal(oralSaturationFraction(14.4, expo), 0.59 + 0.66 / 2)
  expect_equal(oralSaturationFraction(1e6, expo), 0.59)
  expect_equal(oralSaturationFraction(10, expo), 0.998, tolerance = 1e-3)
})
