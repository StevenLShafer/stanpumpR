sample_drug_defaults <- data.frame(Drug = c("propofol", "fentanyl"))
sample_event_defaults <- data.frame(Event = c("Induction", "Intubation", "CPB Start"))

test_that("validateDoseTableInput: full rows pass", {
  valid <- data.frame(Drug = "propofol", Time = "0", Dose = "10", Units = "mg")
  expect_true(validateDoseTableInput(valid, sample_drug_defaults))

  rows <- data.frame(
    Drug  = c("propofol", "fentanyl", "propofol"),
    Time  = c("0", "10", "08:30"),
    Dose  = c("200", "100", "50"),
    Units = c("mg", "mcg", "mcg/kg/min")
  )
  expect_true(validateDoseTableInput(rows, sample_drug_defaults))

  rows <- data.frame(
    Drug  = c("propofol", "fentanyl", "propofol", "", ""),
    Time  = c("0", "10", "08:30", "", ""),
    Dose  = c("200", "100", "50", "", ""),
    Units = c("mg", "mcg", "mcg/kg/min", "", "")
  )
  expect_true(validateDoseTableInput(rows, sample_drug_defaults))

  rows <- data.frame(
    Drug  = rep("propofol", 4),
    Time  = c("0", "5", "10", "15"),
    Dose  = c("0", "10", "150", "2.5"),
    Units = c("mg", "mg/kg", "mcg/kg/min", "mg/hr")
  )
  expect_true(validateDoseTableInput(rows, sample_drug_defaults))

  expect_true(validateDoseTableInput(doseTableInit))

  # The constant-rate oral unit (poRateUnits), amiodarone's
  rows <- data.frame(Drug = "amiodarone", Time = c("0", "2880"), Dose = c("1600", "0"),
                     Units = "mg/day PO")
  expect_true(validateDoseTableInput(rows, data.frame(Drug = "amiodarone")))
})

test_that("validateDoseTableInput: blank placeholder rows are allowed, not rejected", {
  all_blank <- data.frame(Drug = "", Time = "", Dose = "", Units = "")
  expect_true(validateDoseTableInput(all_blank, sample_drug_defaults))

  all_blank <- data.frame(Drug = rep("", 5), Time = rep("", 5), Dose = rep("", 5), Units = rep("", 5))
  expect_true(validateDoseTableInput(all_blank, sample_drug_defaults))

  mixed <- data.frame(
    Drug  = c("propofol", ""),
    Time  = c("0", ""),
    Dose  = c("10", ""),
    Units = c("mg", "")
  )
  expect_true(validateDoseTableInput(mixed, sample_drug_defaults))
})

test_that("validateDoseTableInput: rejects input that isn't a data frame", {
  expect_error(validateDoseTableInput(matrix(1:4, 2, 2)), "structure")
  expect_error(validateDoseTableInput(list(Drug = "propofol")), "structure")
})

test_that("validateDoseTableInput: rejects a data frame missing a required column", {
  missing_units <- data.frame(Drug = "propofol", Time = "0", Dose = "10")
  expect_error(validateDoseTableInput(missing_units), "structure")
})

test_that("validateDoseTableInput: rejects a dose table exceeding the row limit", {
  valid <- data.frame(Drug = "propofol", Time = "0", Dose = "10", Units = "mg")
  not_too_many <- valid[rep(1, MAX_DOSE_ROWS), ]
  expect_true(validateDoseTableInput(not_too_many, sample_drug_defaults))
  too_many <- valid[rep(1, MAX_DOSE_ROWS + 1), ]
  expect_error(validateDoseTableInput(too_many, sample_drug_defaults), "row limit")
})

test_that("validateDoseTableInput: rejects long strings for Drug, Time, and Units", {
  overlong_drug <- data.frame(
    Drug = strrep("a", MAX_DRUGNAME_LENGTH + 1L), Time = "0", Dose = "10", Units = "mg"
  )
  expect_error(validateDoseTableInput(overlong_drug, sample_drug_defaults), "too long")

  overlong_time <- data.frame(
    Drug = "propofol", Time = strrep("1", MAX_TIME_STRING_LENGTH + 1L), Dose = "10", Units = "mg"
  )
  expect_error(validateDoseTableInput(overlong_time, sample_drug_defaults), "too long")

  overlong_units <- data.frame(
    Drug = "propofol", Time = "0", Dose = "10", Units = strrep("m", MAX_UNIT_STRING_LENGTH + 1L)
  )
  expect_error(validateDoseTableInput(overlong_units, sample_drug_defaults), "too long")
})

test_that("validateDoseTableInput: rejects a drug outside the allowlist", {
  bad_drug <- data.frame(Drug = "baddrug", Time = "0", Dose = "10", Units = "mg")
  expect_error(validateDoseTableInput(bad_drug, sample_drug_defaults), "unknown drug")

  bad_drug <- data.frame(Drug = "propofol2", Time = "0", Dose = "10", Units = "mg")
  expect_error(validateDoseTableInput(bad_drug, sample_drug_defaults), "unknown drug")
})

test_that("validateDoseTableInput: rejects dose units outside the allowlist", {
  bad_units <- data.frame(Drug = "propofol", Time = "0", Dose = "10", Units = "lightyears")
  expect_error(validateDoseTableInput(bad_units, sample_drug_defaults), "unknown dose units")
})

test_that("validateDoseTableInput: accepts the inhaled gas units", {
  gas_defaults <- data.frame(Drug = c("nitrousOxide", "sevoflurane"))
  rows <- data.frame(
    Drug  = c("nitrousOxide", "sevoflurane"),
    Time  = c("0", "0"),
    Dose  = c("4", "2"),
    Units = c("L/min", "%")
  )
  expect_true(validateDoseTableInput(rows, gas_defaults))
})

test_that("ensureGasVentilation: leaves a table with no gases alone; a ventilation row alone gets the default", {
  expect_identical(ensureGasVentilation(doseTableInit, 70), doseTableInit)
  # A ventilation row on its own is a ventilated patient: the 0 the dose grid
  # writes for a drug just named is replaced by the default (Shafer,
  # 2026-11-30: "As soon as ventilation is added it should appear on the plot")
  only_vent <- data.frame(Drug = c("ventilation", ""), Time = c("0", ""), Dose = c("0", ""), Units = c("L/min", ""))
  expect_equal(ensureGasVentilation(only_vent, 70)$Dose[1], as.character(defaultGasVentilation(70)))
})

test_that("ensureGasVentilation: adds a ventilation row as soon as a gas is named", {
  # Only the drug name typed so far: no time, dose or units yet.
  DT <- data.frame(
    Drug  = c("propofol", "nitrousOxide", "", ""),
    Time  = c("0", "", "", ""),
    Dose  = c("0", "", "", ""),
    Units = c("mg", "", "", "")
  )
  out <- ensureGasVentilation(DT, weight = 60)
  expect_equal(nrow(out), nrow(DT) + 1L)
  # Inserted below the last filled row, above the trailing blanks.
  expect_equal(out$Drug, c("propofol", "nitrousOxide", "ventilation", "", ""))
  expect_equal(out[3, "Time"], "0")
  # in the row's default unit, fresh gas compensation, at that unit's default
  # (Shafer, 2026-12-02; the default since 2026-12-03)
  expect_equal(out[3, "Units"], GAS_VENTILATION_FGC_UNITS)
  expect_equal(as.numeric(out[3, "Dose"]), defaultGasVentilation(60, compensated = TRUE))
  expect_gt(as.numeric(out[3, "Dose"]), 0)
  expect_true(validateDoseTableInput(out))
  # Idempotent: a second pass changes nothing.
  expect_identical(ensureGasVentilation(out, weight = 60), out)
})

test_that("ensureGasVentilation: replaces a zero, blank or negative ventilation, keeps a positive one", {
  mk <- function(dose, time = "0", units = "L/min") data.frame(
    Drug = c("oxygen", "ventilation", ""), Time = c("0", time, ""),
    Dose = c("2", dose, ""), Units = c("L/min", units, "")
  )
  for (bad in c("0", "", "-3", "abc")) {
    out <- ensureGasVentilation(mk(bad), weight = 70)
    expect_equal(nrow(out), 3L)
    expect_equal(as.numeric(out$Dose[2]), defaultGasVentilation(70))
  }
  # Blank time and units are filled in too, or the row would be dropped on cleaning.
  # A row with no unit takes the default unit, fresh gas compensation, and
  # that unit's default rate; a row in L/min keeps L/min and its 4.5
  out <- ensureGasVentilation(mk("", time = "", units = ""), weight = 70)
  expect_equal(out[2, "Time"], "0")
  expect_equal(out[2, "Units"], GAS_VENTILATION_FGC_UNITS)
  expect_equal(out[2, "Dose"], "6.2")
  out <- ensureGasVentilation(mk("", time = "", units = "L/min"), weight = 70)
  expect_equal(out[2, c("Time", "Dose", "Units")],
               data.frame(Time = "0", Dose = "4.5", Units = "L/min"), ignore_attr = TRUE)

  expect_identical(ensureGasVentilation(mk("6"), weight = 70), mk("6"))
})

test_that("ensureGasVentilation: the smallest patient is ventilated, not apnoeic", {
  DT <- data.frame(Drug = c("oxygen", "sevoflurane", ""), Time = c("0", "0", ""),
                   Dose = c("1", "2", ""), Units = c("L/min", "%", ""), stringsAsFactors = FALSE)
  out <- ensureGasVentilation(DT, weight = MIN_WEIGHT)
  vent <- as.numeric(out$Dose[out$Drug == "ventilation"])
  expect_gt(vent, 0)
  sim <- simulateGases(cleanDoseTable(out), weight = MIN_WEIGHT, maximum = 30)
  alv <- sim$results$Y[sim$results$Drug == "sevoflurane" & sim$results$Site == "Alveolar"]
  expect_gt(utils::tail(alv, 1), 1)
})

test_that("ensureGasVentilation: with the default in place the gases are actually delivered", {
  DT <- data.frame(
    Drug  = c("nitrousOxide", "oxygen", "air"),
    Time  = c("0", "0", "0"),
    Dose  = c("2", "1", "1"),
    Units = c("L/min", "L/min", "L/min")
  )
  sim <- simulateGases(cleanDoseTable(ensureGasVentilation(DT, weight = 60)), weight = 60, maximum = 60)
  alv <- function(g) sim$results$Y[sim$results$Drug == g & sim$results$Site == "Alveolar"]
  expect_gt(utils::tail(alv("nitrousOxide"), 1), 30)
  expect_gt(min(alv("oxygen")), 15)
})

test_that("validateDoseTableInput: rejects wrong doses", {
  ok <- data.frame(Drug = "propofol", Time = "0", Dose = "0", Units = "mg")
  expect_true(validateDoseTableInput(ok, sample_drug_defaults))
  non_finite <- data.frame(Drug = "propofol", Time = "0", Dose = "Inf", Units = "mg")
  expect_error(validateDoseTableInput(non_finite, sample_drug_defaults), "finite")
  negative <- data.frame(Drug = "propofol", Time = "0", Dose = "-5", Units = "mg")
  expect_error(validateDoseTableInput(negative, sample_drug_defaults), "non-negative")
  too_big <- data.frame(Drug = "propofol", Time = "0", Dose = as.character(MAX_DOSE_VALUE + 1), Units = "mg")
  expect_error(validateDoseTableInput(too_big, sample_drug_defaults), "permitted limit")
})

test_that("validateDoseTableInput: rejects an invalid time value", {
  bad_time <- data.frame(Drug = "propofol", Time = "0a", Dose = "10", Units = "mg")
  expect_error(validateDoseTableInput(bad_time, sample_drug_defaults), "invalid time")
})

test_that("validateDoseTableInput: a bad row is caught regardless of its position in the table", {
  bad_row_at <- function(i, column, value) {
    rows <- data.frame(
      Drug  = rep("propofol", 3),
      Time  = c("0", "10", "20"),
      Dose  = c("10", "20", "30"),
      Units = rep("mg", 3)
    )
    rows[[column]][i] <- value
    rows
  }

  expect_error(validateDoseTableInput(bad_row_at(1, "Drug", "evil"), sample_drug_defaults), "unknown drug")
  expect_error(validateDoseTableInput(bad_row_at(2, "Drug", "evil"), sample_drug_defaults), "unknown drug")
  expect_error(validateDoseTableInput(bad_row_at(3, "Drug", "evil"), sample_drug_defaults), "unknown drug")

  expect_error(validateDoseTableInput(bad_row_at(3, "Units", "bogus"), sample_drug_defaults), "unknown dose units")
  expect_error(validateDoseTableInput(bad_row_at(2, "Time", "9:a"), sample_drug_defaults), "invalid time")
  expect_error(validateDoseTableInput(bad_row_at(3, "Dose", "-1"), sample_drug_defaults), "non-negative")
})

test_that("validateDoseTableInput: partial rows are dropped by cleanDoseTable(), so their contents are never validated", {
  evil_but_no_dose <- data.frame(
    Drug = "system('echo pwned')", Time = "0", Dose = "", Units = "mg"
  )
  expect_true(validateDoseTableInput(evil_but_no_dose, sample_drug_defaults))

  evil_but_no_units <- data.frame(
    Drug = "system('echo pwned')", Time = "0", Dose = "10", Units = ""
  )
  expect_true(validateDoseTableInput(evil_but_no_units, sample_drug_defaults))

  bogus_units_but_no_drug <- data.frame(
    Drug = "", Time = "10", Dose = "5", Units = "bogus-units"
  )
  expect_true(validateDoseTableInput(bogus_units_but_no_drug, sample_drug_defaults))

  overlong_but_no_dose <- data.frame(
    Drug = strrep("a", MAX_DRUGNAME_LENGTH + 1L), Time = "0", Dose = "", Units = "mg"
  )
  expect_true(validateDoseTableInput(overlong_but_no_dose, sample_drug_defaults))

  over_max_dose_but_no_units <- data.frame(
    Drug = "propofol", Time = "0", Dose = as.character(MAX_DOSE_VALUE + 1), Units = ""
  )
  expect_true(validateDoseTableInput(over_max_dose_but_no_units, sample_drug_defaults))
})

test_that("validateDoseTableInput: a bad row still errors when it sits alongside a valid row", {
  rows <- data.frame(
    Drug  = c("propofol", "not-a-real-drug"),
    Time  = c("0", "10"),
    Dose  = c("10", "5"),
    Units = c("mg", "mg")
  )
  expect_error(validateDoseTableInput(rows, sample_drug_defaults), "unknown drug")
})

test_that("validateDoseTableInput: a table where every row is partial passes, since nothing survives cleaning", {
  rows <- data.frame(
    Drug  = c("evil-one", "evil-two"),
    Time  = c("0", "10"),
    Dose  = c("", ""),
    Units = c("mg", "mg")
  )
  expect_true(validateDoseTableInput(rows, sample_drug_defaults))
})

test_that("validateDoseTableInput: accepts Drug/Time/Units arriving as factors, not just characters", {
  factor_row <- data.frame(Drug = factor("propofol"), Time = factor("0"), Dose = "10", Units = factor("mg"))
  expect_true(validateDoseTableInput(factor_row, sample_drug_defaults))

  factor_row_bad_drug <- factor_row
  factor_row_bad_drug$Drug <- factor("not-a-real-drug")
  expect_error(validateDoseTableInput(factor_row_bad_drug, sample_drug_defaults), "unknown drug")
})

test_that("validateEventTableInput: full rows pass", {
  valid <- data.frame(Time = "0", Event = "Induction")
  expect_true(validateEventTableInput(valid, sample_event_defaults))

  rows <- data.frame(
    Time  = c("0", "10", "510"),
    Event = c("Induction", "Intubation", "CPB Start")
  )
  expect_true(validateEventTableInput(rows, sample_event_defaults))

  expect_true(validateEventTableInput(eventTableInit))
})

test_that("validateEventTableInput: event times are minutes, checked as numbers", {
  # Stored as numbers whatever the time unit.  As text, 1e5 minutes was
  # "1e+05", not a valid time string, and an event 69 days in stopped the plot.
  long <- data.frame(Time = c(0, 100000, 200000, 524160, 1440 / 7),
                     Event = rep("Induction", 5))
  expect_true(validateEventTableInput(long, sample_event_defaults))
  expect_error(validateEventTableInput(data.frame(Time = -1, Event = "Induction"), sample_event_defaults),
               "invalid time")
  expect_error(validateEventTableInput(data.frame(Time = NA_real_, Event = "Induction"), sample_event_defaults),
               "invalid time")
  expect_error(validateEventTableInput(data.frame(Time = Inf, Event = "Induction"), sample_event_defaults),
               "invalid time")
  # a clock time is converted to minutes when the event is entered; one
  # stored as text is not a time
  expect_error(validateEventTableInput(data.frame(Time = "08:30", Event = "Induction"), sample_event_defaults),
               "invalid time")
})

test_that("validateEventTableInput: extra columns beyond Time and Event are allowed", {
  with_fill <- data.frame(Time = "0", Event = "Induction", Fill = "green")
  expect_true(validateEventTableInput(with_fill, sample_event_defaults))
})

test_that("validateEventTableInput: rejects input that isn't a data frame or is missing a column", {
  expect_error(validateEventTableInput(list(Time = "0", Event = "Induction")), "structure")
  expect_error(validateEventTableInput(matrix(1:4, 2, 2)), "structure")
  expect_error(validateEventTableInput(data.frame(Time = "0")), "structure")
  expect_error(validateEventTableInput(data.frame(Event = "Induction")), "structure")
})

test_that("validateEventTableInput: rejects exceeding the row limit", {
  not_too_many <- data.frame(Time = rep("0", MAX_EVENT_ROWS), Event = rep("Induction", MAX_EVENT_ROWS))
  expect_true(validateEventTableInput(not_too_many, sample_event_defaults))

  too_many <- data.frame(Time = rep("0", MAX_EVENT_ROWS + 1), Event = rep("Induction", MAX_EVENT_ROWS + 1))
  expect_error(validateEventTableInput(too_many, sample_event_defaults), "row limit")
})

test_that("validateEventTableInput: rejects long strings for Time and Event", {
  overlong_event <- data.frame(Time = "0", Event = strrep("a", MAX_DRUGNAME_LENGTH + 1L))
  expect_error(validateEventTableInput(overlong_event, sample_event_defaults), "too long")

  overlong_time <- data.frame(Time = strrep("1", MAX_TIME_STRING_LENGTH + 1L), Event = "Induction")
  expect_error(validateEventTableInput(overlong_time, sample_event_defaults), "too long")
})

test_that("validateEventTableInput: rejects an event outside the allowlist", {
  bad_event <- data.frame(Time = "0", Event = "Nonsense")
  expect_error(validateEventTableInput(bad_event, sample_event_defaults), "unknown event")
})

test_that("validateEventTableInput: rejects an invalid time value", {
  bad_time <- data.frame(Time = "0a", Event = "Induction")
  expect_error(validateEventTableInput(bad_time, sample_event_defaults), "invalid time")
})

test_that("validateEventTableInput: a bad row is caught regardless of its position", {
  bad_row_at <- function(i, column, value) {
    rows <- data.frame(
      Time  = c("0", "10", "20"),
      Event = c("Induction", "Intubation", "CPB Start")
    )
    rows[[column]][i] <- value
    rows
  }

  expect_error(validateEventTableInput(bad_row_at(1, "Event", "evil"), sample_event_defaults), "unknown event")
  expect_error(validateEventTableInput(bad_row_at(2, "Event", "evil"), sample_event_defaults), "unknown event")
  expect_error(validateEventTableInput(bad_row_at(3, "Event", "evil"), sample_event_defaults), "unknown event")
  expect_error(validateEventTableInput(bad_row_at(2, "Time", "9:a"), sample_event_defaults), "invalid time")
})

test_that("validateEventTableInput: blank rows are rejected, unlike the dose table", {
  all_blank <- data.frame(Time = "", Event = "")
  expect_error(validateEventTableInput(all_blank, sample_event_defaults), "unknown event")

  trailing_blank <- data.frame(Time = c("0", ""), Event = c("Induction", ""))
  expect_error(validateEventTableInput(trailing_blank, sample_event_defaults), "unknown event")
})

test_that("validateEventTableInput: accepts Time and Event that aren't character columns", {
  numeric_time <- data.frame(Time = 0, Event = "Induction")
  expect_true(validateEventTableInput(numeric_time, sample_event_defaults))

  factor_event <- data.frame(Time = "0", Event = factor("Induction"))
  expect_true(validateEventTableInput(factor_event, sample_event_defaults))
})

test_that("validateTargetTableInput: full rows pass", {
  expect_true(validateTargetTableInput(data.frame(Time = "10", Target = 2)))

  expect_true(validateTargetTableInput(data.frame(Time = "10", Target = "2")))

  rows <- data.frame(
    Time   = c("0", "10", "08:30"),
    Target = c("1", "2.5", "4")
  )
  expect_true(validateTargetTableInput(rows))

  expect_true(validateTargetTableInput(data.frame(Time = character(0), Target = character(0))))
})

test_that("validateTargetTableInput: blank rows are accepted", {
  all_blank <- data.frame(Time = rep("", 6), Target = rep("", 6))
  expect_true(validateTargetTableInput(all_blank))

  partly_filled <- data.frame(
    Time   = c("10", "20", "", "", "", ""),
    Target = c("2", "3", "", "", "", "")
  )
  expect_true(validateTargetTableInput(partly_filled))
})

test_that("validateTargetTableInput: rejects input that isn't a data frame or is missing a column", {
  expect_error(validateTargetTableInput(list(Time = "10", Target = 2)), "structure")
  expect_error(validateTargetTableInput(matrix(1:4, 2, 2)), "structure")
  expect_error(validateTargetTableInput(data.frame(Time = "10")), "structure")
  expect_error(validateTargetTableInput(data.frame(Target = 2)), "structure")
})

test_that("validateTargetTableInput: rejects exceeding the row limit", {
  not_too_many <- data.frame(Time = rep("10", MAX_TARGET_ROWS), Target = rep("2", MAX_TARGET_ROWS))
  expect_true(validateTargetTableInput(not_too_many))

  too_many <- data.frame(Time = rep("10", MAX_TARGET_ROWS + 1), Target = rep("2", MAX_TARGET_ROWS + 1))
  expect_error(validateTargetTableInput(too_many), "row limit")
})

test_that("validateTargetTableInput: rejects a long or invalid time", {
  ok_length <- data.frame(Time = strrep("1", MAX_TIME_STRING_LENGTH), Target = "2")
  expect_true(validateTargetTableInput(ok_length))

  overlong_time <- data.frame(Time = strrep("1", MAX_TIME_STRING_LENGTH + 1L), Target = "2")
  expect_error(validateTargetTableInput(overlong_time), "overlong time")

  bad_time <- data.frame(Time = "0a", Target = "2")
  expect_error(validateTargetTableInput(bad_time), "invalid time")
})

test_that("validateTargetTableInput: rejects wrong target concentrations", {
  ok <- data.frame(Time = "10", Target = "0")
  expect_true(validateTargetTableInput(ok))

  at_max <- data.frame(Time = "10", Target = as.character(MAX_DOSE_VALUE))
  expect_true(validateTargetTableInput(at_max))

  non_finite <- data.frame(Time = "10", Target = Inf)
  expect_error(validateTargetTableInput(non_finite), "finite")

  not_a_number <- data.frame(Time = "10", Target = "not-a-number")
  expect_error(validateTargetTableInput(not_a_number), "finite")

  negative <- data.frame(Time = "10", Target = "-5")
  expect_error(validateTargetTableInput(negative), "permitted limit")

  too_big <- data.frame(Time = "10", Target = as.character(MAX_DOSE_VALUE + 1))
  expect_error(validateTargetTableInput(too_big), "permitted limit")
})

test_that("validateTargetTableInput: a bad row is caught regardless of its position", {
  bad_row_at <- function(i, column, value) {
    rows <- data.frame(
      Time   = c("0", "5", "10"),
      Target = c("1", "2", "3")
    )
    rows[[column]][i] <- value
    rows
  }

  expect_error(validateTargetTableInput(bad_row_at(1, "Target", "-9")), "permitted limit")
  expect_error(validateTargetTableInput(bad_row_at(2, "Target", "-9")), "permitted limit")
  expect_error(validateTargetTableInput(bad_row_at(3, "Target", "-9")), "permitted limit")
  expect_error(validateTargetTableInput(bad_row_at(2, "Time", "9:a")), "invalid time")
})

test_that("validateTargetTableInput: extra columns and non-character types are accepted", {
  with_extra <- data.frame(Time = "10", Target = "2", Extra = "ignored")
  expect_true(validateTargetTableInput(with_extra))

  factor_target <- data.frame(Time = "10", Target = factor("2"))
  expect_true(validateTargetTableInput(factor_target))
})


test_that("drugHasNonZeroDoses detects any non-zero dose for a drug", {
  dt <- data.frame(
    Drug = c("propofol", "propofol", "fentanyl", "fentanyl", "fentanyl", "ketamine"),
    Dose = c("100", "0", "0", "", "abc", "0")
  )
  expect_true(drugHasNonZeroDoses(dt, "propofol"))
  expect_false(drugHasNonZeroDoses(dt, "fentanyl"))
  expect_false(drugHasNonZeroDoses(dt, "ketamine"))
  expect_false(drugHasNonZeroDoses(dt, "midazolam"))
})

test_that("ensureGasOxygen: adds a blank oxygen row when nitrous oxide is named, fills it once the flow is known", {
  named <- data.frame(
    Drug  = c("propofol", "nitrousOxide", ""),
    Time  = c("0", "0", ""),
    Dose  = c("0", "0", ""),
    Units = c("mg", "L/min", "")
  )
  out <- ensureGasOxygen(named)
  expect_equal(out$Drug, c("propofol", "nitrousOxide", "oxygen", ""))
  expect_equal(out[3, "Dose"], "")          # 21% of an unknown total
  expect_equal(out[3, "Time"], "0")
  expect_equal(out[3, "Units"], "L/min")

  # The user now enters the nitrous oxide flow: the blank oxygen dose is filled.
  out$Dose[2] <- "4"
  filled <- ensureGasOxygen(out)
  # 0.21 / 0.79 * 4 = 1.063 -> 1.1 L/min
  expect_equal(filled[3, "Dose"], "1.1")
  expect_identical(ensureGasOxygen(filled), filled)
})

test_that("ensureGasOxygen: never overwrites an oxygen dose the user entered, and ignores tables without nitrous oxide", {
  mk <- function(o2) data.frame(
    Drug = c("nitrousOxide", "oxygen"), Time = c("0", "0"),
    Dose = c("4", o2), Units = c("L/min", "L/min")
  )
  expect_identical(ensureGasOxygen(mk("2")), mk("2"))
  expect_identical(ensureGasOxygen(mk("0")), mk("0"))

  sevo <- data.frame(Drug = "sevoflurane", Time = "0", Dose = "2", Units = "%")
  expect_identical(ensureGasOxygen(sevo), sevo)
  expect_identical(ensureGasOxygen(doseTableInit), doseTableInit)
})

test_that("ensureGasOxygen: counts the oxygen an air flow already carries", {
  DT <- data.frame(
    Drug = c("nitrousOxide", "air"), Time = c("0", "0"),
    Dose = c("2", "2"), Units = c("L/min", "L/min")
  )
  out <- ensureGasOxygen(DT)
  Q_O2 <- as.numeric(out$Dose[out$Drug == "oxygen"])
  # (0.21 * 4 - 0.2093 * 2) / 0.79 = 0.533 -> 0.53 (two significant figures
  # below 1 L/min)
  expect_equal(Q_O2, 0.53)
  # Rounding the flow moves the fraction off 21% slightly.
  expect_equal((Q_O2 + AIR_FRACTION_O2 * 2) / (Q_O2 + 4), 0.21, tolerance = 0.05)
})

test_that("roundGasFlows: rounds L/min gas rows to 0.1 and nothing else", {
  DT <- data.frame(
    Drug  = c("propofol", "oxygen", "nitrousOxide", "ventilation", "sevoflurane", "air"),
    Time  = rep("0", 6),
    Dose  = c("1.234", "1.26", "2", "4.449", "2.15", ""),
    Units = c("mg", "L/min", "L/min", "L/min", "%", "L/min")
  )
  out <- roundGasFlows(DT)
  expect_equal(out$Dose, c("1.234", "1.3", "2", "4.4", "2.15", ""))
  expect_identical(roundGasFlows(out), out)
  expect_identical(roundGasFlows(doseTableInit), doseTableInit)
})

test_that("applyGasTableRules: nitrous oxide alone yields oxygen and ventilation rows", {
  DT <- data.frame(
    Drug = c("nitrousOxide", ""), Time = c("0", ""),
    Dose = c("2", ""), Units = c("L/min", "")
  )
  out <- applyGasTableRules(DT, weight = 60)
  expect_equal(out$Drug, c("nitrousOxide", "oxygen", "ventilation", ""))
  expect_equal(out$Dose[2], "0.53")                      # 0.21 / 0.79 * 2 = 0.53
  expect_equal(as.numeric(out$Dose[3]), defaultGasVentilation(60, compensated = TRUE))
  expect_equal(out$Units[3], GAS_VENTILATION_FGC_UNITS)
  expect_true(validateDoseTableInput(out))
  expect_identical(applyGasTableRules(out, weight = 60), out)
  expect_identical(applyGasTableRules(doseTableInit, 60), doseTableInit)
})

# Steven L. Shafer, 2026-11-29: "When any gas is started, air is selected
# automatically ... Start Air at the same rate as the ventilator."
test_that("ensureGasAir: a gas with no fresh gas is given air at the ventilator's rate", {
  mk <- function(drug, dose) data.frame(Drug = c(drug, ""), Time = c(rep("0", length(drug)), ""),
                                        Dose = c(dose, ""), Units = c(rep("L/min", length(drug)), ""))
  DT <- mk(c("sevoflurane", "ventilation"), c("0", "5.1"))
  DT$Units[1] <- "%"
  out <- ensureGasAir(DT)
  expect_equal(out$Drug, c("sevoflurane", "air", "ventilation", ""))
  expect_equal(out$Dose[2], "5.1")
  expect_equal(out[2, c("Time", "Units")], data.frame(Time = "0", Units = "L/min"), ignore_attr = TRUE)
  expect_true(validateDoseTableInput(out))
  expect_identical(ensureGasAir(out), out)
  # the whole chain from a name typed alone, and idempotent
  typed <- data.frame(Drug = c("sevoflurane", ""), Time = "", Dose = "", Units = "")
  ruled <- applyGasTableRules(typed, weight = 70)
  expect_equal(ruled$Drug, c("sevoflurane", "air", "ventilation", ""))
  expect_equal(ruled$Dose[2], ruled$Dose[3])
  expect_identical(applyGasTableRules(ruled, weight = 70), ruled)

  # An air row at 0 at the start is given the rate (Shafer, 2026-12-01: "Do
  # not start at air = 0"); one the user set above 0 is left alone
  zero <- mk(c("sevoflurane", "air", "ventilation"), c("0", "0", "5.1"))
  expect_equal(ensureGasAir(zero)$Dose[1:3], c("0", "5.1", "5.1"))
  set <- mk(c("sevoflurane", "air", "ventilation"), c("0", "0.5", "5.1"))
  expect_identical(ensureGasAir(set), set)
  # Left alone: a carrier already flowing, no ventilation to take the rate
  # from, no gas
  o2 <- mk(c("sevoflurane", "oxygen", "ventilation"), c("2", "2", "5.1"))
  expect_identical(ensureGasAir(o2), o2)
  noVent <- mk("sevoflurane", "0")
  expect_identical(ensureGasAir(noVent), noVent)
  expect_identical(ensureGasAir(doseTableInit), doseTableInit)
  # an oxygen flow still blank or 0 is not a carrier
  blank <- mk(c("oxygen", "sevoflurane", "ventilation"), c("", "0", "5.1"))
  expect_true("air" %in% ensureGasAir(blank)$Drug)
  # the smallest patient's air is the ventilation's rate, to two significant
  # figures (Shafer, 2026-12-01), where 0.1 L/min was 16 times it
  small <- applyGasTableRules(typed, weight = MIN_WEIGHT)
  expect_equal(small$Dose[small$Drug == "air"], small$Dose[small$Drug == "ventilation"])
  expect_identical(applyGasTableRules(small, weight = MIN_WEIGHT), small)
})

# Steven L. Shafer, 2026-11-30: "As soon as ventilation is added it should
# appear on the plot. Additionally, as soon as ventilation is added, air
# should be added to maintain the equivalent alveolar oxygen as breathing room
# air."  Until then the rule looked for a fresh gas anywhere in the table, so
# oxygen that started at minute 10 left the circle closed until it did.
test_that("ensureGasAir: air from the moment the ventilation starts", {
  mk <- function(drug, time, dose, units = "L/min")
    data.frame(Drug = c(drug, ""), Time = c(time, ""), Dose = c(dose, ""),
               Units = c(rep(units, length.out = length(drug)), ""))
  # a ventilation row alone
  alone <- ensureGasAir(mk("ventilation", "0", "4.5"))
  expect_equal(alone$Drug, c("air", "ventilation", ""))
  expect_equal(alone$Dose[1], "4.5")
  expect_identical(ensureGasAir(alone), alone)
  # typed alone with no rate: the default, then air at it
  typed <- applyGasTableRules(data.frame(Drug = c("ventilation", ""), Time = "", Dose = "", Units = ""), 70)
  expect_equal(typed$Drug, c("air", "ventilation", ""))
  expect_equal(typed$Dose[1], typed$Dose[2])
  expect_true(validateDoseTableInput(typed))

  # oxygen that starts only later: air from the start
  late <- ensureGasAir(mk(c("sevoflurane", "oxygen", "ventilation"), c("0", "10", "0"),
                          c("2", "2", "4.5"), c("%", "L/min", "L/min")))
  expect_equal(late$Drug, c("sevoflurane", "oxygen", "air", "ventilation", ""))
  expect_equal(late$Time[3], "0")
  # an air row of the user's own that starts later: air from the start too
  lateAir <- ensureGasAir(mk(c("air", "ventilation"), c("10", "0"), c("3.5", "4.5")))
  expect_equal(sum(lateAir$Drug == "air"), 2)
  expect_true("0" %in% lateAir$Time[lateAir$Drug == "air"])
  expect_identical(ensureGasAir(lateAir), lateAir)

  # left alone: a fresh gas flowing when the ventilation starts
  o2 <- mk(c("oxygen", "ventilation"), c("0", "0"), c("2", "4.5"))
  expect_identical(ensureGasAir(o2), o2)
  # air at 0 for the start, the oxygen only later: the air is set
  closed <- ensureGasAir(mk(c("air", "oxygen", "ventilation"), c("0", "10", "0"), c("0", "2", "4.5")))
  expect_equal(closed$Dose[1:3], c("4.5", "2", "4.5"))
  # the ventilation starts later than the fresh gas
  early <- mk(c("oxygen", "ventilation"), c("0", "5"), c("2", "4.5"))
  expect_identical(ensureGasAir(early), early)
  # oxygen turned off before the ventilation starts is not a flow (Devin on
  # PR 1088): the setting in force then is the later 0
  stopped <- ensureGasAir(mk(c("oxygen", "oxygen", "ventilation"), c("0", "5", "10"), c("2", "0", "4.5")))
  expect_equal(stopped$Time[stopped$Drug == "air"], "10")
  running <- mk(c("oxygen", "oxygen", "ventilation"), c("0", "5", "10"), c("0", "2", "4.5"))
  expect_identical(ensureGasAir(running), running)
  # clock times: the ventilation's own time counts, another does not
  clock <- mk(c("oxygen", "ventilation"), c("08:30", "08:30"), c("2", "4.5"))
  expect_identical(ensureGasAir(clock), clock)
  clockLate <- ensureGasAir(mk(c("oxygen", "ventilation"), c("08:40", "08:30"), c("2", "4.5")))
  expect_equal(clockLate$Time[clockLate$Drug == "air"], "08:30")
  # an earlier clock time is a flow already running (CodeRabbit on PR 1088)
  clockEarly <- mk(c("oxygen", "ventilation"), c("08:20", "08:30"), c("2", "4.5"))
  expect_identical(ensureGasAir(clockEarly), clockEarly)
  clockStopped <- ensureGasAir(mk(c("oxygen", "oxygen", "ventilation"), c("08:10", "08:20", "08:30"),
                                  c("2", "0", "4.5")))
  expect_true("air" %in% clockStopped$Drug)
  # the earliest ventilation, whatever the order of the rows (CodeRabbit)
  unsorted <- ensureGasAir(mk(c("ventilation", "ventilation"), c("10", "0"), c("6", "4.5")))
  expect_equal(unsorted$Time[unsorted$Drug == "air"], "0")
  expect_equal(unsorted$Dose[unsorted$Drug == "air"], "4.5")
  # a row the simulation drops (no units) does not stop a gas
  noUnits <- mk(c("oxygen", "oxygen", "ventilation"), c("0", "5", "10"), c("2", "0", "4.5"))
  noUnits$Units[2] <- ""
  expect_identical(ensureGasAir(noUnits), noUnits)
  # a blank air row for later is left for later; air is added at the start
  laterBlank <- ensureGasAir(mk(c("air", "ventilation"), c("10", "0"), c("", "4.5")))
  airRows <- laterBlank[laterBlank$Drug == "air", ]
  expect_equal(airRows$Dose[airRows$Time == "0"], "4.5")
  expect_equal(airRows$Dose[airRows$Time == "10"], "")
  # air set to 0 before the start: that row is given the rate, and a blank
  # air row beside it is not filled as well
  zeroThenBlank <- ensureGasAir(mk(c("air", "air", "ventilation"), c("0", "9", "10"), c("0", "", "4.5")))
  expect_equal(zeroThenBlank$Dose[1:3], c("4.5", "", "4.5"))
})

# Steven L. Shafer, 2026-12-01: "When oxygen is on, the ventilator is on, and
# the rules kick in.  stanpumpR does not support oxygen in the absence of
# oxygen delivery."  Until then any fresh gas above 0 counted as a supply.
test_that("air is added when the fresh gas at the start brings less oxygen than is consumed", {
  gas <- function(drug, dose) data.frame(Drug = drug, Time = "0", Dose = dose, Units = "L/min",
                                         stringsAsFactors = FALSE)
  # 0.26 L/min consumed at 70 kg, read at the flowmeter
  expect_equal(gasOxygenAtFlowmeter(70), 0.0035 * 70 * 293.15 / 273.15)
  # the air is at the ventilation's rate, 6.2 L/min in the default unit,
  # L/min (FGC), since 2026-12-03 (it was 4.5 with the row in L/min)
  short <- applyGasTableRules(gas("oxygen", "0.2"), 70)
  expect_equal(short$Dose[short$Drug == "air"], "6.2")
  expect_equal(short$Dose[short$Drug == "oxygen"], "0.2")
  # the rules settle: a second pass changes nothing
  expect_identical(applyGasTableRules(short, 70), short)
  # enough oxygen: no air
  enough <- applyGasTableRules(gas("oxygen", "0.3"), 70)
  expect_false("air" %in% enough$Drug)
  # nitrous oxide alone at 0.1 L/min, whose 21% of oxygen rounds to 0
  # (Gemini's round-3 audit, G-01)
  n2o <- applyGasTableRules(gas("nitrousOxide", "0.1"), 70)
  expect_equal(n2o$Dose[n2o$Drug == "air"], "6.2")
  # an air flow at 0 for the start is set; one above 0 is the user's
  closed <- applyGasTableRules(gas(c("oxygen", "air"), c("0.2", "0")), 70)
  expect_equal(closed$Dose[closed$Drug == "air"], "6.2")
  low <- applyGasTableRules(gas(c("oxygen", "air"), c("0.2", "0.1")), 70)
  expect_equal(low$Dose[low$Drug == "air"], "0.1")
  # a larger patient consumes more: 0.3 L/min is short at 100 kg
  big <- applyGasTableRules(gas("oxygen", "0.3"), 100)
  expect_true("air" %in% big$Drug)
})

# Steven L. Shafer, 2026-12-01: "There should also be a minimum ventilator
# setting that assures oxygenation on room air.  The ventilator can start
# faster than that setting, but not slower."
test_that("the ventilator does not start below the least ventilation that oxygenates on air", {
  expect_equal(minimumGasVentilation(70), 3.5)
  # in proportion to the oxygen consumption, (4 / 70)^0.75 of 3.5 (Richard
  # Epstein's review, 2026-12-07; 50 mL/kg/min, 0.2 L/min, until then)
  expect_equal(minimumGasVentilation(4), 0.41)
  expect_lte(minimumGasVentilation(0.5), defaultGasVentilation(0.5))
  rows <- function(time, dose) data.frame(Drug = "ventilation", Time = time, Dose = dose,
                                          Units = "L/min", stringsAsFactors = FALSE)
  slow <- applyGasTableRules(rows("0", "1"), 70)
  expect_equal(slow$Dose[slow$Drug == "ventilation"], "3.5")
  expect_equal(slow$Dose[slow$Drug == "air"], "3.5")
  expect_identical(applyGasTableRules(slow, 70), slow)
  # faster is left alone
  fast <- applyGasTableRules(rows("0", "8"), 70)
  expect_equal(fast$Dose[fast$Drug == "ventilation"], "8")
  # only the start: a later row may go lower
  later <- applyGasTableRules(rows(c("0", "30"), c("4.5", "1")), 70)
  expect_equal(later$Dose[later$Drug == "ventilation"], c("4.5", "1"))
  # the earliest row is the start, whatever the order of the rows
  swapped <- applyGasTableRules(rows(c("30", "0"), c("4.5", "1")), 70)
  expect_equal(swapped$Dose[swapped$Drug == "ventilation"], c("4.5", "3.5"))
  # and the engine's patient is oxygenated there, on air at the same rate
  sim <- simulateGases(data.frame(Drug = c("air", "ventilation"), Time = 0, Dose = 3.5),
                       weight = 70, age = 40, maximum = 240)
  expect_gt(min(gasArterialOxygen(sim)$SaO2), 90)
})

# Steven L. Shafer, 2026-12-01: "Yes to adding oxygen when at altitude", so
# that a run cannot start hypoxic there.
test_that("at altitude the rules add oxygen with the air", {
  vent <- data.frame(Drug = "ventilation", Time = "0", Dose = "4.5", Units = "L/min",
                     stringsAsFactors = FALSE)
  expect_equal(gasStartOxygenFraction(0), AIR_FRACTION_O2)
  expect_equal(gasStartOxygenFraction(NA), AIR_FRACTION_O2)
  # the inspired oxygen of air at sea level
  f <- gasStartOxygenFraction(5000)
  expect_equal(f * (barometricPressure(5000) - 47), AIR_FRACTION_O2 * (barometricPressure(0) - 47))
  expect_false("oxygen" %in% applyGasTableRules(vent, 70, 0)$Drug)
  high <- applyGasTableRules(vent, 70, 5000)
  expect_equal(high$Drug, c("air", "oxygen", "ventilation"))
  expect_equal(high$Dose, c("3.4", "1.1", "4.5"))
  expect_identical(applyGasTableRules(high, 70, 5000), high)
  # air already flowing: oxygen is added to it
  onAir <- applyGasTableRules(rbind(transform(vent, Drug = "air"), vent), 70, 5000)
  expect_equal(onAir$Dose[onAir$Drug == "oxygen"], "1.4")
  # The starting oxygen is a floor there: a lower flow is raised, a higher
  # one kept (Devin on PR 1147: oxygen added at a low altitude stayed as it
  # was when the altitude was raised)
  low <- rbind(transform(vent, Drug = "air"), transform(vent, Drug = "oxygen", Dose = "0.5"), vent)
  expect_equal(applyGasTableRules(low, 70, 5000)$Dose, c("4.5", "1.4", "4.5"))
  more <- rbind(transform(vent, Drug = "air"), transform(vent, Drug = "oxygen", Dose = "3"), vent)
  expect_identical(applyGasTableRules(more, 70, 5000), more)
  climbed <- applyGasTableRules(applyGasTableRules(rbind(transform(vent, Drug = "air"), vent), 70, 1000),
                                70, 7000)
  expect_equal(climbed$Dose[climbed$Drug == "oxygen"], "3.2")
  # nothing at a hundred metres
  expect_false("oxygen" %in% applyGasTableRules(vent, 70, 100)$Drug)
  # behind a vapour the oxygen is sized for the whole fresh gas, and the
  # oxygen consumed is read at the ambient pressure
  vapour <- applyGasTableRules(rbind(transform(vent, Drug = "sevoflurane", Dose = "4", Units = "%"), vent),
                               70, 5000)
  expect_gt(as.numeric(vapour$Dose[vapour$Drug == "oxygen"]), 1.1)
  # (each flow is rounded to 0.1 L/min as a flowmeter is set; with sea level
  # at 760 Torr, 2026-12-02, the air is 3.2 where it was 3.3)
  expect_equal(sum(as.numeric(vapour$Dose[vapour$Drug %in% c("air", "oxygen")])), 4.5, tolerance = 0.03)
  thin <- rbind(transform(vent, Drug = "oxygen", Dose = "0.3"), vent)
  expect_false("air" %in% applyGasTableRules(thin, 70, 0)$Drug)
  expect_true("air" %in% applyGasTableRules(thin, 70, 5000)$Drug)
  # the engine's patient starts oxygenated and is not stopped
  for (altitude in c(3000, 5000, 7000)) {
    d <- applyGasTableRules(vent, 70, altitude)
    sim <- simulateGases(data.frame(Drug = d$Drug, Time = 0, Dose = as.numeric(d$Dose)),
                         weight = 70, height = 170, age = 35, sex = "male", maximum = 30,
                         altitude = altitude)
    expect_null(gasHypoxiaStop(sim))
    expect_gt(utils::tail(gasArterialOxygen(sim)$SaO2, 1), 93)
  }
})

test_that("flows below 1 L/min keep two significant figures", {
  expect_equal(gasFlowRound(c(4.56, 1.04, 0.964, 0.0637, 0)), c(4.6, 1, 0.96, 0.064, 0))
  DT <- data.frame(Drug = c("air", "oxygen", "ventilation"), Time = "0",
                   Dose = c("0.0637", "0.04", "0.0637"), Units = "L/min", stringsAsFactors = FALSE)
  out <- roundGasFlows(DT)
  expect_equal(out$Dose, c("0.064", "0.04", "0.064"))
  expect_identical(roundGasFlows(out), out)
})

# Devin's and CodeRabbit's reviews of PR 1142
test_that("the starting rules read the setting the engine reads", {
  mk <- function(drug, time, dose, units = "L/min")
    data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
  # two ventilation rows at the start: the last is the one in force
  tied <- ensureGasVentilation(mk(c("ventilation", "ventilation"), c("0", "0"), c("4.5", "1")), 70)
  expect_equal(tied$Dose, c("4.5", "3.5"))
  # a row the simulation drops (no units) is not the earliest
  dropped <- ensureGasVentilation(mk(c("ventilation", "ventilation"), c("0", "10"), c("4.5", "1"),
                                     c("", "L/min")), 70)
  expect_equal(dropped$Dose[2], "3.5")
  # 0.3 L/min of oxygen is enough at 75 kg, behind 10% desflurane too: the
  # vaporizer adds its vapour to the carrier and takes none of the oxygen
  # away (until 2026-12-02 the vapour displaced a tenth of it, and air was
  # added)
  plain <- applyGasTableRules(mk(c("oxygen", "ventilation"), "0", c("0.3", "4.5")), 75)
  expect_false("air" %in% plain$Drug)
  vapour <- applyGasTableRules(mk(c("desflurane", "oxygen", "ventilation"), "0", c("10", "0.3", "4.5"),
                                  c("%", "L/min", "L/min")), 75)
  expect_false("air" %in% vapour$Drug)
})

# CodeRabbit's review of PR 1147
test_that("the floor goes to the earliest row after incomplete rows are repaired", {
  DT <- data.frame(Drug = c("ventilation", "ventilation"), Time = c("", "10"), Dose = c("0", "1"),
                   Units = "L/min", stringsAsFactors = FALSE)
  out <- ensureGasVentilation(DT, 70)
  # the repaired row is the start; the later, lower setting is the user's
  expect_equal(out$Time, c("0", "10"))
  expect_equal(out$Dose, c(as.character(defaultGasVentilation(70)), "1"))
})

# Steven L. Shafer, 2026-12-02: the rules order clock times from the Procedure
# start, as the simulation does, so a gas started before midnight is running
# when the ventilation starts after it.  Until then they were compared by the
# time of day, and this table was given air it did not need.
test_that("the gas rules order clock times from the Procedure start, across midnight", {
  mk <- function(drug, time, dose, units = "L/min")
    data.frame(Drug = c(drug, ""), Time = c(time, ""), Dose = c(dose, ""),
               Units = c(rep(units, length.out = length(drug)), ""))
  over <- mk(c("oxygen", "ventilation"), c("23:50", "00:10"), c("2", "4.5"))
  expect_identical(applyGasTableRules(over, 70, 0, reference = "23:00"), over)
  # without the start, by the time of day, as before
  expect_true("air" %in% applyGasTableRules(over, 70)$Drug)
  # oxygen that starts only after the ventilation, across midnight: air at the start
  late <- applyGasTableRules(mk(c("oxygen", "ventilation"), c("00:10", "23:50"), c("2", "4.5")),
                             70, 0, reference = "23:00")
  expect_equal(late$Time[late$Drug == "air"], "23:50")
  # the earliest ventilation row is the one before midnight, and it is the
  # one held to the minimum
  two <- applyGasTableRules(mk(c("oxygen", "ventilation", "ventilation"), c("23:30", "00:10", "23:50"),
                               c("2", "1", "1")), 70, 0, reference = "23:00")
  expect_equal(two$Dose[two$Drug == "ventilation"], c("1", as.character(minimumGasVentilation(70))))
  # a start that cannot be read, or none: the time of day
  expect_identical(gasTimeValue("00:10", "")$value, 10)
  expect_identical(gasTimeValue("00:10", NULL)$value, 10)
  expect_identical(gasTimeValue(c("23:50", "00:10", "5"), "23:00")$value, c(50, 70, 5))
  expect_identical(applyGasTableRules(over, 70, 0, reference = "23:00"),
                   applyGasTableRules(applyGasTableRules(over, 70, 0, reference = "23:00"), 70, 0, reference = "23:00"))
})

# Devin's review of PR 1167: a clock table also takes offsets ("1", a minute
# after the start), and the rules compared only like with like, so an oxygen
# shut off at "1" was not seen from a ventilation started at 00:00.  With the
# table's format every time is on the simulation's scale.
test_that("the gas rules read offsets and clock times on one scale", {
  mk <- function(drug, time, dose, units = "L/min")
    data.frame(Drug = c(drug, ""), Time = c(time, ""), Dose = c(dose, ""),
               Units = c(rep(units, length.out = length(drug)), ""))
  how <- list(reference = "23:59", unit = "minutes")
  off <- mk(c("oxygen", "oxygen", "ventilation"), c("23:59", "1", "00:00"), c("2", "0", "4.5"))
  out <- applyGasTableRules(off, 70, 0, reference = how)
  expect_equal(out$Time[out$Drug == "air"], "00:00")
  expect_identical(applyGasTableRules(out, 70, 0, reference = how), out)
  # the shut-off a minute later than the ventilation's start: still flowing
  on <- mk(c("oxygen", "oxygen", "ventilation"), c("23:59", "2", "00:00"), c("2", "0", "4.5"))
  expect_identical(applyGasTableRules(on, 70, 0, reference = how), on)
  # a clock time and its offset are one time; the last entered is in force
  tie <- mk(c("oxygen", "oxygen", "ventilation"), c("00:00", "1", "00:00"), c("2", "0", "4.5"))
  expect_true("air" %in% applyGasTableRules(tie, 70, 0, reference = how)$Drug)
  # hours: 0.5 is 30 minutes after the start
  hours <- list(reference = "23:00", unit = "hours")
  expect_identical(gasTimeValue(c("23:50", "0.5", "00:10"), hours)$value, c(50, 30, 70))
  # elapsed time in hours: "1:30" and "1.5" are one time
  elapsed <- list(reference = REFERENCE_TIME_NONE, unit = "hours")
  expect_identical(gasTimeValue(c("1:30", "1.5"), elapsed)$value, c(90, 90))
  expect_identical(gasTimeValue(c("1:30", "1.5"), elapsed)$clock, c(FALSE, FALSE))
  # a clock table whose start cannot be read: by kind, as without a format
  expect_identical(gasTimeValue(c("00:10", "5"), list(reference = "", unit = "minutes")),
                   gasTimeValue(c("00:10", "5")))
  expect_null(gasRuleTiming(list(reference = NA_character_, unit = "minutes")))
  expect_null(gasRuleTiming(c("08:00", "09:00")))
  expect_identical(gasRuleTiming("08:00"), list(reference = "08:00", unit = "minutes"))
})

test_that("a ventilation with a rate and no time or units is completed, not dropped (Gemini round 4, C-01)", {
  for (blank in c("Time", "Units")) {
    dt <- data.frame(Drug = c("sevoflurane", "ventilation"), Time = c("0", "0"),
                     Dose = c("2", "4.5"), Units = c("%", "L/min"), stringsAsFactors = FALSE)
    dt[[blank]][2] <- ""
    out <- cleanDoseTable(applyGasTableRules(dt, weight = 70))
    vent <- out[out$Drug == "ventilation", ]
    expect_equal(nrow(vent), 1)
    # with no unit the row takes the default unit, fresh gas compensation
    # (since 2026-12-03), whose floor at 70 kg is 4.8 L/min, so the 4.5 typed
    # is raised to it; with its unit and no time it is kept as typed
    expect_equal(c(vent$Time, vent$Dose, vent$Units),
                 if (blank == "Units") c("0", "4.8", GAS_VENTILATION_FGC_UNITS) else c("0", "4.5", "L/min"))
    expect_true("air" %in% out$Drug)
  }
  # a complete row beside it is the ventilation; the unfinished one is left
  dt <- data.frame(Drug = c("ventilation", "ventilation"), Time = c("0", ""),
                   Dose = c("4.5", "6"), Units = "L/min", stringsAsFactors = FALSE)
  expect_equal(ensureGasVentilation(dt, weight = 70), dt)
})


# Steven L. Shafer, 2026-12-02: fresh gas compensation is the default unit of
# the ventilation row (the default since 2026-12-03).  The Stanford Draeger
# Primus has a fresh gas decoupling valve.  Air still starts at the
# ventilation's rate, and a row that already carries a unit keeps it.
test_that("the rules add the ventilation in L/min (FGC), with air at its rate", {
  dt <- data.frame(Drug = c("sevoflurane", ""), Time = c("0", ""), Dose = c("0", ""),
                   Units = c("%", ""), stringsAsFactors = FALSE)
  out <- applyGasTableRules(dt, weight = 70)
  vent <- out[out$Drug == "ventilation", ]
  expect_equal(c(vent$Time, vent$Dose, vent$Units), c("0", "6.2", GAS_VENTILATION_FGC_UNITS))
  air <- out[out$Drug == "air", ]
  expect_equal(c(air$Time, air$Dose, air$Units), c("0", "6.2", "L/min"))
  expect_true(validateDoseTableInput(out))
  expect_identical(applyGasTableRules(out, weight = 70), out)
  # the library's own default unit, offered first
  d <- getDrugDefaultsGlobal()
  expect_equal(d$Default.Units[d$Drug == "ventilation"], GAS_VENTILATION_FGC_UNITS)
  expect_equal(unlist(d$Units[d$Drug == "ventilation"])[1], GAS_VENTILATION_FGC_UNITS)

  # the plot opens where it did: the same ventilation delivered and an
  # arterial carbon dioxide of 40 mmHg, with nothing rebreathed
  sim <- simulateGases(cleanDoseTable(out), weight = 70, age = 40, maximum = 60,
                       height = 170, sex = "male")
  expect_equal(max(sim$ventilation), 6.2, tolerance = 1e-8)
  expect_equal(max(sim$rebreathed, na.rm = TRUE), 0)
  co2 <- gasCarbonDioxide(sim)
  expect_equal(co2$PaCO2[1], 40, tolerance = 1e-6)
  expect_equal(co2$PaCO2[nrow(co2)], 40, tolerance = 0.005)
})

test_that("a ventilation row in L/min, as an earlier link carries it, is read as before", {
  link <- data.frame(Drug = c("sevoflurane", "air", "ventilation"), Time = "0",
                     Dose = c("2", "4.5", "4.5"), Units = c("%", "L/min", "L/min"),
                     stringsAsFactors = FALSE)
  expect_identical(applyGasTableRules(link, weight = 70), link)
  # its own default and its own floor, not fresh gas compensation's
  zero <- link
  zero$Dose[3] <- "0"
  expect_identical(applyGasTableRules(zero, weight = 70), link)
  low <- link
  low$Dose[3] <- "1"
  out <- applyGasTableRules(low, weight = 70)
  expect_equal(c(out$Dose[3], out$Units[3]), c("3.5", "L/min"))
  # and one in L/min (FGC) below its floor is raised to that unit's
  low$Units[3] <- GAS_VENTILATION_FGC_UNITS
  out <- applyGasTableRules(low, weight = 70)
  expect_equal(c(out$Dose[3], out$Units[3]), c("4.8", GAS_VENTILATION_FGC_UNITS))
})

# Devin's round-6 audit, F-02: the gas rules wrote into the user's table when
# the altitude changed, without a word
test_that("what the gas rules changed is said in words", {
  before <- data.frame(Drug = c("ventilation", "air", "oxygen", "sevoflurane"), Time = "0",
                       Dose = c("6.2", "4", "2", "2.5"),
                       Units = c("L/min (FGC)", "L/min", "L/min", "%"), stringsAsFactors = FALSE)
  after <- applyGasTableRules(before, 70, 7000)
  said <- gasRulesChangeText(before, after)
  expect_match(said, "oxygen [0-9.]+ L/min at 0")
  expect_match(said, "does not undo")
  expect_null(gasRulesChangeText(before, before))
})

# Richard Epstein's review, 2026-12-07: the oxygen consumption, and with it
# the default and least ventilation and the oxygen the rules supply, follow
# the patient's cardiac output, by body composition where the patient is known
test_that("the gas rules follow the patient's own oxygen consumption", {
  vent <- data.frame(Drug = c("sevoflurane", "ventilation"), Time = "0", Dose = c("2", ""),
                     Units = c("%", ""), stringsAsFactors = FALSE)
  body <- getGasBody(150, height = 170, age = 35, sex = "male")
  own <- applyGasTableRules(vent, 150, body = body)
  weightOnly <- applyGasTableRules(vent, 150)
  expect_equal(own$Dose[own$Drug == "ventilation"], "8.8")
  expect_equal(weightOnly$Dose[weightOnly$Drug == "ventilation"], "11")
  expect_equal(gasMetabolicSize(150, body), body$VO2 / 0.245)
  expect_equal(gasMetabolicSize(70), 1)
  # the oxygen the rules count as consumed, read at the flowmeters
  expect_equal(gasOxygenAtFlowmeter(150, body), body$VO2 * 293.15 / 273.15)
})
