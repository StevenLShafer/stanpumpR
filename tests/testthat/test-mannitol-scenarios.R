# The mannitol teaching scenarios (R/help-scenarios.R, MANNITOL_SCENARIOS):
# the five added on 2026-12-27 for Steven L. Shafer ("Please create several
# teaching scenarios for the use of stanpumpR in titrating mannitol. I want to
# share these with Mike Todd and ask for his feedback on what we've built"),
# beside mannitol-osmolar-gap, whose own numbers are held by
# test-osmolar-gap.R.
#
# Every number a page quotes is recomputed here from the scenario as it
# loads, so a change to the model, the units or the update that moves one
# fails here before the page is wrong.  A number is held to half a unit of
# the last figure the page prints.
#
# Drafted by Claude Code, 2026-12-27, at the request of Steven L. Shafer.

mannitolNoEvents <- data.frame(Time = numeric(0), Event = character(0), stringsAsFactors = FALSE)
mannitolFraction <- 0.555   # mOsm/kg of osmolality per mmol/L of mannitol
hour <- 60

mannitolRows <- function(...) {
  do.call(rbind, lapply(list(...), function(x)
    data.frame(Drug = x[1], Time = as.numeric(x[2]), Dose = as.numeric(x[3]), Units = x[4],
               stringsAsFactors = FALSE)))
}

# The osmolality mannitol's panel plots, at the times asked for
mannitolOsmolality <- function(s, at, doses = s$doses, events = s$events, patient = list(),
                               maximum = s$options$maximum) {
  p <- utils::modifyList(s$patient, patient)
  # modifyList() drops a NULL, so a cleared creatinine is said with NA
  creatinine <- if (is.null(p$creatinine) || is.na(p$creatinine)) NULL else p$creatinine
  DT <- data.frame(Drug = doses$Drug, Time = doses$Time, Dose = doses$Dose, Units = doses$Units,
                   stringsAsFactors = FALSE)
  w <- suppressMessages(withOutputTimes(at, simulateDrugsWithCovariates(
    DT, if (is.null(events)) mannitolNoEvents else events, p$weight, p$height, p$age, p$sex,
    maximum, FALSE, osmolality = p$osmolality, creatinine = creatinine)))$mannitol$wide
  w$Plasma[match(at, w$Time)]
}

# The model's clearance (mL/min), steady-state volume (L) and terminal
# half-life (hours), the last from the eigenvalues of the rate matrix
mannitolKinetics <- function(s, patient = list(), physiology = NULL) {
  p <- utils::modifyList(s$patient, patient)
  creatinine <- if (is.null(p$creatinine) || is.na(p$creatinine)) NULL else p$creatinine
  set <- suppressMessages(getDrugPK("mannitol", p$weight, p$height, p$age, p$sex,
                                    creatinine = creatinine, physiology = physiology))$PK[[1]]
  K <- matrix(c(-(set$cl1 + set$cl2 + set$cl3) / set$v1, set$cl2 / set$v2, set$cl3 / set$v3,
                set$cl2 / set$v1, -set$cl2 / set$v2, 0,
                set$cl3 / set$v1, 0, -set$cl3 / set$v3), 3, byrow = TRUE)
  c(clearance = 1000 * set$cl1, volume = set$v1 + set$v2 + set$v3,
    halfLife = log(2) / min(abs(Re(eigen(K)$values))) / 60)
}

# Within half a unit of the last figure the page prints
expect_quoted <- function(value, quoted, digits = 1, info = NULL) {
  expect_true(all(abs(value - quoted) < 0.51 * 10^-digits),
              info = paste(c(info, "computed", format(value, digits = 8), "quoted", format(quoted)),
                           collapse = " "))
}

test_that("the mannitol scenarios are one set, listed on each of their pages", {
  scenarios <- helpScenarios()
  dosing <- vapply(scenarios, function(s) "mannitol" %in% s$doses$Drug, logical(1))
  ids <- vapply(scenarios[dosing], function(s) s$id, character(1))
  # every scenario that gives mannitol is in the list, and nothing else is
  expect_setequal(MANNITOL_SCENARIOS, ids)
  expect_false(anyDuplicated(MANNITOL_SCENARIOS) > 0)
  drugDefaults <- getDrugDefaultsGlobal()
  for (id in MANNITOL_SCENARIOS) {
    s <- helpScenarioById(id)
    expect_length(helpScenarioCheck(s, drugDefaults), 0)
    # each page ends with the one generated list, which links all six
    expect_match(helpReadMarkdown(paste0("scenarios/", id)), "<!-- generated: mannitol-scenarios -->",
                 fixed = TRUE, info = id)
    html <- as.character(helpScenarioPageHTML(id))
    for (other in MANNITOL_SCENARIOS)
      expect_match(html, sprintf('data-help-page="scenarios/%s"', other), fixed = TRUE,
                   info = paste(id, other))
    # a research and teaching model, said on every page
    expect_match(html, "not</strong> a dose recommendation", fixed = TRUE, info = id)
  }
  # in the order they are meant to be read, with their titles
  listed <- strsplit(helpMannitolScenariosMarkdown(), "\n", fixed = TRUE)[[1]]
  expect_length(listed, length(MANNITOL_SCENARIOS))
  expect_equal(sub("^.*\\(help:scenarios/([a-z0-9-]+)\\)$", "\\1", listed),
               unname(MANNITOL_SCENARIOS))
  expect_match(listed[1], "^1\\. \\[Mannitol at craniotomy")
  # and the osmolar gap's help page carries the list too
  expect_match(helpReadMarkdown("models/osmolar-gap"), "<!-- generated: mannitol-scenarios -->",
               fixed = TRUE)
  # their baselines are entered, not the default
  expect_true(all(vapply(setdiff(MANNITOL_SCENARIOS, "mannitol-osmolar-gap"),
                         function(id) helpScenarioById(id)$patient$osmolality, numeric(1)) %in%
                    c(290, 295)))
})

test_that("mannitol at craniotomy gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-craniotomy-dose")
  b <- s$patient$osmolality
  expect_equal(s$doses$Units, "g/kg over 30 min")
  expect_equal(c(s$doses$Dose, s$patient$weight), c(1, 70))
  at <- 0:480
  y <- mannitolOsmolality(s, at)
  rise <- y - b
  # the peak, at the end of the infusion, and the mannitol under it
  expect_equal(at[which.max(y)], 30)
  expect_quoted(max(y), 304.2)
  expect_quoted(max(rise), 14.2)
  expect_quoted(max(rise) / mannitolFraction, 26, digits = 0)
  expect_quoted(max(rise) / mannitolFraction * 18.2, 470, digits = -1)
  # half of the rise is gone by 79 minutes
  expect_equal(at[min(which(rise <= max(rise) / 2 & at > 30))], 79)
  expect_quoted(rise[match(c(2, 4, 8) * hour, at)], c(5.5, 3.7, 2.0))
  expect_quoted(mannitolKinetics(s)[["halfLife"]], 4.4)
  # inside the band from 19 to 46 minutes
  expect_equal(c(at[min(which(y >= 300))], at[min(which(y < 300 & at > 30))]), c(19, 46))

  # Try next: other doses, in proportion
  dose <- function(d) mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, d, "g/kg over 30 min")))
  expect_quoted(max(dose(0.5)), 297.1); expect_quoted(max(dose(0.5)) - b, 7.1)
  expect_quoted(max(dose(0.25)), 293.6); expect_quoted(max(dose(0.25)) - b, 3.6)
  expect_quoted(max(dose(1.5)) - b, 21, digits = 0)
  expect_equal(dose(0.5) - b, rise / 2, tolerance = 1e-9)
  # faster and slower, as a rate and its zero
  fast <- mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, 4, "g/kg/hr"),
                                                        c("mannitol", 15, 0, "g/kg/hr")))
  expect_equal(at[which.max(fast)], 15)
  expect_quoted(max(fast), 307.5); expect_quoted(max(fast) - b, 17.5)
  expect_quoted(fast[at == 30], 301.0)
  expect_quoted(c(fast[at == 60], y[at == 60]), c(297.8, 298.5))
  expect_true(all(abs(fast - y)[at >= 60] < 1))
  slow <- mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, 1, "g/kg/hr"),
                                                        c("mannitol", 60, 0, "g/kg/hr")))
  expect_equal(at[which.max(slow)], 60)
  expect_quoted(max(slow), 301.4); expect_quoted(max(slow) - b, 11.4)
  # a second dose adds to what is left of the first
  second <- mannitolOsmolality(s, at, doses = mannitolRows(
    c("mannitol", 0, 1, "g/kg over 30 min"), c("mannitol", 180, 0.5, "g/kg over 30 min")))
  expect_quoted(second[at == 180], 294.4)
  expect_equal(at[at > 180][which.max(second[at > 180])], 210)
  expect_quoted(max(second[at > 180]), 301.1)
  # the baseline moves the whole curve and nothing else
  lower <- mannitolOsmolality(s, at, patient = list(osmolality = 280))
  expect_quoted(max(lower), 294.2)
  expect_equal(lower, y - 10, tolerance = 1e-9)
  # Background: a smaller patient's rise
  woman <- mannitolOsmolality(s, at, patient = list(weight = 60, height = 165, sex = SEX_FEMALE))
  expect_quoted(max(woman) - b, 16.5)
})

test_that("mannitol in obesity gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-obesity")
  b <- s$patient$osmolality
  p <- s$patient
  expect_equal(c(p$weight, p$height, p$age), c(120, 165, 50))
  expect_quoted(p$weight / (p$height / 100)^2, 44, digits = 0)
  at <- 0:480
  y <- mannitolOsmolality(s, at)
  lean <- mannitolOsmolality(s, at, patient = list(weight = 60))
  expect_quoted(max(y), 313.3); expect_quoted(max(y) - b, 23.3)
  expect_quoted((max(y) - b) / mannitolFraction, 42, digits = 0)
  expect_quoted((max(y) - b) / mannitolFraction * 18.2, 760, digits = -1)
  expect_quoted(max(lean), 306.5); expect_quoted(max(lean) - b, 16.5)
  expect_quoted((max(y) - b) / (max(lean) - b), 1.4)
  # fat-free mass and the volume mannitol distributes in
  ffm <- c(ffmAlSallami(120, 165, 50, SEX_FEMALE), ffmAlSallami(60, 165, 50, SEX_FEMALE))
  expect_quoted(ffm, c(57.6, 39.7))
  expect_quoted(ffm[1] / ffm[2], 1.45, digits = 2)
  heavy <- mannitolKinetics(s); light <- mannitolKinetics(s, list(weight = 60))
  expect_quoted(c(heavy[["volume"]], light[["volume"]]), c(26.0, 17.9))
  expect_quoted(c(heavy[["clearance"]], light[["clearance"]]), c(75, 51), digits = 0)
  expect_quoted(c(y[at == 120], lean[at == 120], y[at == 240], lean[at == 240]) - b, c(9.2, 6.6, 6.2, 4.6))
  # Try next: the dose in grams that matches, and a dose by ideal body weight
  grams <- function(g) max(mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, g, "g over 30 min")))) - b
  expect_quoted(grams(85), 16.5)
  expect_quoted(c(85 / 120, 85 / ffm[1], 60 / ffm[2]), c(0.71, 1.48, 1.51), digits = 2)
  expect_quoted(45.5 + 2.3 * (165 / 2.54 - 60), 57, digits = 0)   # Devine
  expect_quoted(grams(60), 11.6)
  # repeated: every peak and trough about 40% above the lighter woman's
  qid <- mannitolRows(c("mannitol", 0, 1, "g/kg over 30 min qid"))
  when <- c(48 * hour + 30, 54 * hour - 1)
  ratio <- (mannitolOsmolality(s, when, doses = qid, maximum = 4320) - b) /
    (mannitolOsmolality(s, when, doses = qid, patient = list(weight = 60), maximum = 4320) - b)
  expect_true(all(ratio > 1.35 & ratio < 1.45), info = format(ratio))
})

test_that("mannitol with reduced renal function gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-reduced-renal-function")
  b <- s$patient$osmolality
  expect_equal(s$patient$creatinine, 2)
  expect_equal(c(s$doses$Dose, s$doses$Units), c("0.5", "g/kg over 30 min qid"))
  k <- mannitolKinetics(s)
  expect_quoted(k[["clearance"]], 15, digits = 0)
  expect_quoted(k[["halfLife"]], 14, digits = 0)
  pkWeight <- pkSizeFactors(60, 160, 72, SEX_FEMALE, TRUE)$pkWeight
  expect_quoted(creatinineClearanceCG(pkWeight, 72, SEX_FEMALE, 2), 20, digits = 0)
  troughs <- mannitolOsmolality(s, c(6, 12, 24, 48, 72) * hour - 1) - b
  expect_quoted(troughs, c(3.7, 6.4, 9.9, 12.8, 13.7))
  expect_quoted(troughs[5] / mannitolFraction, 25, digits = 0)
  expect_quoted(troughs[5] / mannitolFraction * 18.2, 450, digits = -1)
  peaks <- mannitolOsmolality(s, c(0, 24, 66) * hour + 30)
  expect_quoted(peaks, c(299, 309, 312), digits = 0)
  # each dose adds about the same
  expect_quoted(c(peaks[1] - b, peaks[2] - b - troughs[3]), c(9, 9), digits = 0)
  # the same patient with the creatinine field cleared
  blank <- list(creatinine = NA)
  kb <- mannitolKinetics(s, blank)
  expect_quoted(kb[["clearance"]], 38, digits = 0)
  expect_quoted(kb[["halfLife"]], 5.8)
  expect_quoted(mannitolOsmolality(s, c(24, 48, 72) * hour - 1, patient = blank) - b, c(4.1, 4.3, 4.3))
  expect_quoted(mannitolOsmolality(s, 66 * hour + 30, patient = blank), 303, digits = 0)

  # Try next: the four regimens of the table, read before the dose at 72 hours
  regimen <- function(dose, frequency, interval) {
    v <- mannitolOsmolality(s, c(72 * hour - 1, (72 - interval) * hour + 30),
                            doses = mannitolRows(c("mannitol", 0, dose, paste("g/kg over 30 min", frequency))))
    c(trough = v[1] - b, peak = v[2], daily = dose * 24 / interval)
  }
  table <- rbind(regimen(0.5, "qid", 6), regimen(0.5, "tid", 8), regimen(0.25, "qid", 6), regimen(0.25, "tid", 8))
  expect_equal(table[, "daily"], c(2, 1.5, 1, 0.75))
  expect_quoted(table[, "trough"], c(13.7, 9.8, 6.9, 4.9))
  expect_quoted(table[, "peak"], c(312.3, 308.4, 301.2, 299.2))
  perGram <- table[, "trough"] / table[, "daily"]
  expect_true(all(perGram > 6.5 & perGram < 6.9), info = format(perGram))
  # a change of regimen after a day replaces the schedule from its own time
  changed <- mannitolRows(c("mannitol", 0, 0.5, "g/kg over 30 min qid"),
                          c("mannitol", 24 * hour, 0.25, "g/kg over 30 min tid"))
  given <- expandScheduledDoses(changed, 4320)$dose
  given <- given[given$Dose > 0, ]
  given <- given[order(given$Time), ]
  expect_equal(given$Time / hour, c(0, 6, 12, 18, seq(24, 72, by = 8)))
  expect_equal(given$Dose, c(rep(0.5, 4), rep(0.25, 7)))
  expect_quoted(mannitolOsmolality(s, c(24, 48, 72) * hour - 1, doses = changed) - b, c(9.9, 6.5, 5.4))
  # other creatinines
  expect_quoted(mannitolOsmolality(s, 72 * hour - 1, patient = list(creatinine = 1.5)) - b, 9.9)
  expect_quoted(mannitolOsmolality(s, 72 * hour - 1, patient = list(creatinine = 3)) - b, 20.5)
})

test_that("mannitol when the kidneys fail gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-kidney-injury")
  b <- s$patient$osmolality
  # one physiology event: the kidneys at a quarter of normal from 24 hours
  expect_equal(nrow(s$events), 1)
  expect_equal(c(s$events$Time, s$events$Event), c("1440", PHYSIOLOGY_EVENT_NAME))
  expect_equal(physiologyEventDecode(s$events$Settings)[["renal"]], 0.25)
  expect_true(PLOT_ID_EVENTS %in% s$options$addedPlots)
  expect_match(as.character(helpScenarioPageHTML(s$id)), "Kidney", fixed = TRUE)
  k <- mannitolKinetics(s)
  expect_quoted(k[["clearance"]], 87, digits = 0); expect_quoted(k[["halfLife"]], 4.2)
  failed <- mannitolKinetics(s, physiology = c(liver = 1, renal = 0.25, cardiac = 1, gi = 1, temperature = 37))
  expect_quoted(failed[["clearance"]], 22, digits = 0); expect_quoted(failed[["halfLife"]], 15, digits = 0)
  expect_equal(failed[["clearance"]], k[["clearance"]] / 4, tolerance = 1e-9)

  before <- c(24, 30, 36, 42, 48, 72) * hour - 1
  troughs <- mannitolOsmolality(s, before) - b
  expect_quoted(troughs[1], 4, digits = 0)
  expect_quoted(troughs[-1], c(9.7, 13.7, 16.8, 19.1, 23.9))
  # the first day is the model's own, and without the event it carries on
  untouched <- mannitolOsmolality(s, before, events = NULL) - b
  expect_equal(troughs[1], untouched[1], tolerance = 1e-6)
  expect_quoted(untouched[-1], rep(4, 5), digits = 0)
  expect_true(all(abs(diff(untouched[-1])) < 0.02))
  peaks <- mannitolOsmolality(s, c(18, 36, 42, 66) * hour + 30)
  expect_quoted(peaks[1], 308, digits = 0)
  # 320 is first passed with the dose at 42 hours
  expect_lt(peaks[2], 320); expect_gt(peaks[3], 320)
  expect_quoted(peaks[4], 328, digits = 0)
  expect_quoted(30 / mannitolFraction, 54, digits = 0)
  expect_quoted(30 / mannitolFraction * 18.2, 1000, digits = -2)

  # Try next: stopped at 36 hours, with these kidneys and with normal ones
  stopped <- mannitolRows(c("mannitol", 0, 1, "g/kg over 30 min qid"),
                          c("mannitol", 36 * hour, 0, "g/kg over 30 min qid"))
  expect_quoted(mannitolOsmolality(s, c(36, 48, 60, 72) * hour, doses = stopped) - b, c(13.7, 7.9, 4.5, 2.6))
  expect_quoted(mannitolOsmolality(s, 48 * hour, doses = stopped, events = NULL) - b, 0.6)
  # reduced instead
  reduced <- mannitolRows(c("mannitol", 0, 1, "g/kg over 30 min qid"),
                          c("mannitol", 36 * hour, 0.5, "g/kg over 30 min tid"))
  expect_quoted(mannitolOsmolality(s, c(44, 52, 60, 68) * hour - 1, doses = reduced) - b,
                c(12.4, 11.5, 10.8, 10.4))
  # another severity, applied at the same time
  severity <- function(f) {
    e <- s$events
    e$Settings <- physiologyEventEncode(c(renal = f))
    mannitolOsmolality(s, c(48, 72) * hour - 1, events = e) - b
  }
  expect_quoted(severity(0.5), c(10.4, 11.1))
  expect_quoted(severity(0.1), c(29, 45), digits = 0)
})

test_that("the rising osmolality with a steady gap gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-osmolality-not-mannitol")
  p <- s$patient
  # the same patient and doses as the scenario it mirrors
  mirror <- helpScenarioById("mannitol-osmolar-gap")
  expect_equal(s$doses, mirror$doses)
  expect_equal(p[c("age", "weight", "height", "sex")], mirror$patient[c("age", "weight", "height", "sex")])
  # the page's chemistry: each measured osmolality less the calculated one is
  # the gap entered, and the first measured osmolality is the baseline
  sodium <- c(140, 142, 145, 147, 148); glucose <- c(108, 126, 126, 108, 108); bun <- rep(14, 5)
  calculated <- 2 * sodium + glucose / 18 + bun / 2.8
  measured <- c(295, 308, 317, 315, 322)
  expect_equal(calculated, c(291, 296, 302, 305, 307))
  expect_equal(measured - calculated, s$measurements$Concentration)
  expect_equal(s$measurements$Time, c(0, 715, 1435, 2155, 2875))
  expect_equal(p$osmolality, measured[1])
  expect_equal(c(measured[5] - measured[1], 2 * (sodium[5] - sodium[1])), c(27, 16))
  expect_gt(measured[5], 320)

  DT <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                   Units = s$doses$Units, stringsAsFactors = FALSE)
  at <- c(2155, 2875, 4315)
  halfLife <- function(set) {
    K <- matrix(c(-(set$cl1 + set$cl2 + set$cl3) / set$v1, set$cl2 / set$v2, set$cl3 / set$v3,
                  set$cl2 / set$v1, -set$cl2 / set$v2, 0,
                  set$cl3 / set$v1, 0, -set$cl3 / set$v3), 3, byrow = TRUE)
    log(2) / min(abs(Re(eigen(K)$values))) / 60
  }
  run <- function(obs = s$measurements) {
    build <- function(individual = NULL)
      recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = p$age, weight = p$weight,
                    height = p$height, sex = p$sex, osmolality = p$osmolality, individual = individual)
    res <- suppressMessages(bayesianUpdateDrugs(
      build(), DT, mannitolNoEvents, obs, rebuild = function(drug, individual) build(individual)[[drug]]))
    out <- suppressMessages(withOutputTimes(at, processdoseTable(DT, mannitolNoEvents, res$drugs, 4320, FALSE)))
    fit <- res$fits$mannitol
    gapAt <- function(e) { g <- osmolarGapSeries(e, fit$gapBaseline); stats::approx(g$Time, g$Y, at)$y }
    list(fit = fit, problems = res$problems, patient = gapAt(out$mannitol),
         model = gapAt(out[["mannitol (population)"]]),
         osmolality = out$mannitol$wide$Plasma[match(2875, out$mannitol$wide$Time)],
         halfLives = c(halfLife(res$drugs$mannitol$PK$default),
                       halfLife(res$drugs[["mannitol (population)"]]$PK$default)))
  }
  loaded <- run()
  expect_true(loaded$fit$converged)
  expect_length(loaded$problems, 0)
  expect_quoted(c(loaded$fit$clearance, loaded$fit$volume), c(1.05, 0.98), digits = 2)
  expect_quoted(loaded$fit$gapBaseline, 7, digits = 0)
  # the troughs level off, the patient's and the model's nearly together
  expect_quoted(c(loaded$patient[2], loaded$model[2]), c(13.6, 14.3))
  expect_equal(loaded$patient[1], loaded$patient[2], tolerance = 0.01)
  # a day after the last dose the gap is back at his own
  expect_equal(loaded$patient[3], loaded$fit$gapBaseline, tolerance = 0.03)
  # the trough mannitol, and the osmolality mannitol alone produces there
  expect_quoted(loaded$patient[2] - loaded$fit$gapBaseline, 6.7)
  expect_quoted(loaded$osmolality, 298.7)
  expect_quoted(loaded$osmolality - p$osmolality, 3.7)
  expect_quoted(measured[5] - loaded$osmolality, 23, digits = 0)

  # Try next: the gaps made to climb
  climbing <- s$measurements
  climbing$Concentration[3:5] <- c(22, 28, 35)
  up <- run(climbing)
  expect_quoted(up$fit$clearance, 0.60, digits = 2)
  expect_quoted(up$halfLives, c(8.0, 4.2))
  expect_quoted(c(up$patient[2], up$model[2]), c(25.6, 16.1))
  # one high gap alone
  one <- s$measurements
  one$Concentration[5] <- 35
  expect_quoted(run(one)$fit$clearance, 0.84, digits = 2)
  # an osmolality typed in the gap's place is not used
  typed <- s$measurements
  typed$Concentration[5] <- 322
  wrong <- run(typed)
  expect_match(paste(wrong$problems, collapse = " "), "is not used", fixed = TRUE)
  expect_equal(nrow(wrong$fit$observations), 4)
  expect_false(322 %in% wrong$fit$observations$Measured)
  # without the gap from before the first dose
  without <- run(s$measurements[-1, ])
  expect_quoted(without$fit$clearance, 1.10, digits = 2)
  expect_quoted(without$fit$gapBaseline, 7.8)
})

test_that("a schedule is still refused for mannitol, for the reason that still holds", {
  # the refusal no longer says its units cannot write separate doses, which
  # they can since 2026-12-26
  entry <- recalculatePK(NULL, getDrugDefaultsGlobal(),
                         mannitolRows(c("mannitol", 0, 1, "g/kg over 30 min qid")),
                         age = 45, weight = 80, height = 178, sex = SEX_MALE)$mannitol
  why <- tdmScheduleNonlinear("mannitol", entry)
  expect_match(why, "A schedule for mannitol is not yet offered", fixed = TRUE)
  expect_match(why, "no validated target", fixed = TRUE)
  expect_false(grepl("separate", why, fixed = TRUE))
})
