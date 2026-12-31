# The mannitol teaching scenarios (R/help-scenarios.R, MANNITOL_SCENARIOS):
# the five added on 2026-12-27 for Steven L. Shafer ("Please create several
# teaching scenarios for the use of stanpumpR in titrating mannitol. I want to
# share these with Mike Todd and ask for his feedback on what we've built"),
# beside mannitol-osmolar-gap, whose own numbers are held by
# test-osmolar-gap.R; and the two added on 2026-12-30 after Michael M. Todd's
# review of the set, the same dose over 15 minutes and as a 5-minute bolus,
# with what his review added to the pages that were there (the dose that
# reaches 320, one 100 g bag in obesity, the first peak in renal impairment).
# The bolus page's comparison with a measured bolus (Ravussin 1986) came
# the same day, once the three papers behind that page had been read in full.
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
    # each page ends with the one generated list, which links every one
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
  # the three that differ only in how fast the dose is given are read together
  expect_equal(unname(MANNITOL_SCENARIOS[1:3]),
               c("mannitol-craniotomy-dose", "mannitol-fifteen-minutes", "mannitol-bolus"))
  expect_length(MANNITOL_SCENARIOS, 8)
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
  # faster, in the unit the page names, which is the rate and its zero
  fast <- mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, 1, "g/kg over 15 min")))
  expect_equal(fast, mannitolOsmolality(s, at, doses = mannitolRows(
    c("mannitol", 0, 4, "g/kg/hr"), c("mannitol", 15, 0, "g/kg/hr"))), tolerance = 1e-12)
  expect_equal(at[which.max(fast)], 15)
  expect_quoted(max(fast), 307.5); expect_quoted(max(fast) - b, 17.5)
  expect_quoted(fast[at == 30], 301.0)
  expect_quoted(c(fast[at == 60], y[at == 60]), c(297.8, 298.5))
  expect_true(all(abs(fast - y)[at >= 60] < 1))
  bolus <- mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, 1, "g/kg over 5 min")))
  expect_equal(at[which.max(bolus)], 5)
  expect_quoted(max(bolus), 316, digits = 0)
  # slower, which is still a rate and its zero
  slow <- mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, 1, "g/kg/hr"),
                                                        c("mannitol", 60, 0, "g/kg/hr")))
  expect_equal(at[which.max(slow)], 60)
  expect_quoted(max(slow), 301.4); expect_quoted(max(slow) - b, 11.4)
  # Look for 320: 2 g/kg is still inside the band, and the dose that reaches
  # it from this baseline, at each of the three lengths (Background)
  expect_quoted(max(dose(2)), 318.5); expect_quoted(max(dose(2)) - b, 28.5)
  expect_lt(max(dose(2)), 320)
  expect_quoted((320 - b) / c(max(rise), max(fast) - b), c(2.1, 1.7))
  expect_quoted((320 - b) / (max(bolus) - b), 1.15, digits = 2)
  # repeated with normal kidneys, mannitol's own part stays well short of it:
  # the first day of the kidney-injury scenario, 18 above the baseline
  injury <- helpScenarioById("mannitol-kidney-injury")
  expect_quoted(mannitolOsmolality(injury, 18 * hour + 30) - injury$patient$osmolality, 18, digits = 0)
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

test_that("mannitol over 15 minutes gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-fifteen-minutes")
  first <- helpScenarioById("mannitol-craniotomy-dose")
  b <- s$patient$osmolality
  expect_equal(s$doses$Units, "g/kg over 15 min")
  expect_equal(s$doses$Dose, 1)
  # the same patient and dose as the craniotomy scenario: only the length differs
  expect_equal(s$patient, first$patient)
  expect_equal(s$options$maximum, 120)
  expect_quoted(350 / 15, 23, digits = 0)                        # mL a minute
  at <- 0:120
  y <- mannitolOsmolality(s, at)
  rise <- y - b
  half <- mannitolOsmolality(s, at, doses = first$doses) - b      # over 30 minutes
  expect_equal(at[which.max(y)], 15)
  expect_quoted(max(y), 307.5); expect_quoted(max(rise), 17.5)
  expect_quoted(max(half), 14.2)
  expect_quoted(max(rise) / mannitolFraction, 32, digits = 0)
  expect_quoted(max(rise) / mannitolFraction * 18.2, 570, digits = -1)
  # the extra height does not last
  expect_quoted(rise[at == 30], 11.0)
  expect_quoted(c(rise[at == 60], half[at == 60]), c(7.8, 8.5))
  expect_quoted(c(rise[at == 120], half[at == 120]), c(5.3, 5.5))
  expect_true(all(abs(rise - half)[at >= 60] < 1))
  # half of the rise is gone by 49 minutes, 34 after the infusion ends
  gone <- at[min(which(rise <= max(rise) / 2 & at > 15))]
  expect_equal(gone, 49); expect_equal(gone - 15, 34)
  # inside the band from 6 to 37 minutes
  fine <- seq(0, 60, by = 0.05)
  inBand <- fine[mannitolOsmolality(s, fine) >= 300]
  expect_quoted(range(inBand), c(6, 37), digits = 0)

  # Try next: the study's typical patient of the 1 g/kg group, a woman and a man
  mgPerMl <- function(rise) rise / mannitolFraction * 182.17 / 1000
  kaneda <- list(weight = 93, height = 168, age = 56, sex = SEX_FEMALE)
  woman <- max(mannitolOsmolality(s, at, patient = kaneda)) - b
  man <- max(mannitolOsmolality(s, at, patient = utils::modifyList(kaneda, list(sex = SEX_MALE)))) - b
  expect_quoted(woman + b, 314.5); expect_quoted(woman, 24.5)
  expect_quoted(woman / mannitolFraction, 44, digits = 0)
  expect_quoted(c(mgPerMl(woman), mgPerMl(man)), c(8.1, 6.7))
  expect_quoted(man, 20.5)
  # other doses, and the dose that reaches 320
  dose <- function(d) max(mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, d, "g/kg over 15 min"))))
  expect_quoted(c(dose(0.5), dose(1.5)), c(298.7, 316.2))
  expect_quoted(c(dose(0.5), dose(1.5)) - b, c(8.7, 26.2))
  expect_quoted(dose(2), 325, digits = 0); expect_gt(dose(2), 320)
  expect_quoted((320 - b) / max(rise), 1.7)
  # repeated every 6 hours: peaks 311.6, troughs 4.3 above the baseline
  qid <- mannitolRows(c("mannitol", 0, 1, "g/kg over 15 min qid"))
  expect_quoted(mannitolOsmolality(s, c(48, 66) * hour + 15, doses = qid, maximum = 4320), c(311.6, 311.6))
  expect_quoted(mannitolOsmolality(s, c(48, 72) * hour - 1, doses = qid, maximum = 4320) - b, c(4.3, 4.3))

  # Background: the measured peaks of Kaneda 2010 (7.1 and 3.3 mg/mL) lie
  # between the model's woman and man of each group's size
  expect_gt(mgPerMl(woman), 7.1); expect_lt(mgPerMl(man), 7.1)
  low <- list(weight = 79, height = 167, age = 56, sex = SEX_FEMALE)
  halfDose <- mannitolRows(c("mannitol", 0, 0.5, "g/kg over 15 min"))
  lowWoman <- mgPerMl(max(mannitolOsmolality(s, at, doses = halfDose, patient = low)) - b)
  lowMan <- mgPerMl(max(mannitolOsmolality(s, at, doses = halfDose,
                                           patient = utils::modifyList(low, list(sex = SEX_MALE)))) - b)
  expect_quoted(c(lowWoman, lowMan), c(3.7, 3.1))
  expect_gt(lowWoman, 3.3); expect_lt(lowMan, 3.3)
  # weighted as each group was (9 women and 3 men; 7 and 3): 7.7 and 3.5
  # mg/mL, 9% and 7% above the measured means (docs/mannitol.md)
  weighted <- c((9 * mgPerMl(woman) + 3 * mgPerMl(man)) / 12, (7 * lowWoman + 3 * lowMan) / 10)
  expect_quoted(weighted, c(7.7, 3.5))
  expect_quoted(100 * (weighted / c(7.1, 3.3) - 1), c(9, 7), digits = 0)
  expect_true(all(abs(weighted - c(7.1, 3.3)) < c(1.1, 0.7)))
  # the model's volumes and distribution half-lives for this patient
  set <- suppressMessages(getDrugPK("mannitol", 70, 170, 50, SEX_MALE))$PK[[1]]
  expect_quoted(set$v1, 2.9)
  expect_quoted(set$v1 + set$v2 + set$v3, 25, digits = 0)
  K <- matrix(c(-(set$cl1 + set$cl2 + set$cl3) / set$v1, set$cl2 / set$v2, set$cl3 / set$v3,
                set$cl2 / set$v1, -set$cl2 / set$v2, 0,
                set$cl3 / set$v1, 0, -set$cl3 / set$v3), 3, byrow = TRUE)
  halfLives <- log(2) / sort(abs(Re(eigen(K)$values)), decreasing = TRUE)   # minutes
  expect_lt(halfLives[1], 1)
  expect_quoted(halfLives[2], 24, digits = 0)
})

test_that("mannitol as a bolus gives the numbers its page quotes", {
  s <- helpScenarioById("mannitol-bolus")
  first <- helpScenarioById("mannitol-craniotomy-dose")
  b <- s$patient$osmolality
  expect_equal(s$doses$Units, "g/kg over 5 min")
  expect_equal(s$doses$Dose, 1)
  expect_equal(s$patient, first$patient)
  expect_equal(s$options$maximum, 120)
  expect_equal(350 / 5, 70)                                      # mL a minute
  at <- 0:120
  over <- function(minutes, d = 1, per = "g/kg")
    mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, d, sprintf("%s over %d min", per, minutes)))) - b
  rise <- mannitolOsmolality(s, at) - b
  expect_equal(rise, over(5), tolerance = 1e-12)
  expect_equal(at[which.max(rise)], 5)
  expect_quoted(max(rise) + b, 316, digits = 0); expect_quoted(max(rise), 26, digits = 0)
  # how fast the osmolality rises at each length: 5, 1.2 and 0.5 mOsm/kg a minute
  expect_quoted(max(rise) / 5, 5, digits = 0)
  expect_quoted(c(max(over(15)) / 15, max(over(30)) / 30), c(1.2, 0.5))
  expect_quoted(max(rise) / mannitolFraction, 47, digits = 0)
  expect_quoted(max(rise) / mannitolFraction * 18.2, 850, digits = -1)
  # the peak is over almost at once
  expect_quoted(rise[match(c(6, 8), at)], c(18.6, 14.7))
  fine <- seq(5, 30, by = 0.05)
  after <- mannitolOsmolality(s, fine) - b
  expect_quoted(fine[min(which(after <= max(rise) / 2))] - 5, 8, digits = 0)
  # the table: the peak and the rise at 30 minutes, 1 hour and 2 hours
  row <- function(r) c(max(r), r[match(c(30, 60, 120), at)])
  expect_quoted(row(rise), c(26.0, 10.3, 7.5, 5.2))
  expect_quoted(row(over(15)), c(17.5, 11.0, 7.8, 5.3))
  expect_quoted(row(over(30)), c(14.2, 14.2, 8.5, 5.5))
  expect_equal(c(at[which.max(over(15))], at[which.max(over(30))]), c(15, 30))
  # the summary: from an hour on the bolus and the 30-minute infusion differ
  # by about 1 mOsm/kg or less, and half of the rise is gone within ten
  # minutes of the bolus's end
  expect_true(all(abs(over(30) - rise)[at >= 60] < 1.05))
  expect_lt(fine[min(which(after <= max(rise) / 2))] - 5, 10)
  expect_match(s$summary, "about 1 mOsm/kg or less", fixed = TRUE)
  # from an hour on the bolus has bought nothing: the slower, the more is left
  expect_true(all(over(30)[at >= 60] >= over(15)[at >= 60] & over(15)[at >= 60] >= rise[at >= 60]))

  # Try next: slower
  expect_quoted(c(max(over(15)), max(over(30))) + b, c(307.5, 304.2))
  # half the dose as a bolus peaks about where the whole dose over 30 minutes does
  halfDose <- over(5, 0.5)
  expect_quoted(max(halfDose) + b, 303.0); expect_quoted(max(halfDose), 13.0)
  expect_lt(abs(max(halfDose) - max(over(30))), 1.5)
  expect_quoted(halfDose[match(c(60, 120), at)], c(3.7, 2.6))
  # a whole 100 g bag in this 70 kg man, at the three lengths
  expect_quoted(max(over(5, 100, "g")) + b, 327, digits = 0)
  expect_quoted(max(over(5, 100, "g")), 37, digits = 0)
  expect_gt(max(over(5, 100, "g")) + b, 320)
  expect_quoted(c(max(over(15, 100, "g")), max(over(30, 100, "g"))) + b, c(315.0, 310.3))
  # the dose that reaches 320 from this baseline
  expect_quoted((320 - b) / max(rise), 1.15, digits = 2)
  expect_quoted((320 - b) / c(max(over(15)), max(over(30))), c(1.7, 2.1))
  # the unit is one dose: it has no repeating form
  expect_false(any(grepl("over 5 min ", getDrugDefaults("mannitol")$Units[[1]], fixed = TRUE)))
  # Background: the first phase that sets a bolus's peak
  set <- suppressMessages(getDrugPK("mannitol", 70, 170, 50, SEX_MALE))$PK[[1]]
  expect_quoted(set$v1, 2.9)
})

test_that("the bolus page sets the model against the bolus Ravussin measured", {
  # Ravussin and colleagues, J Neurosurg 1986;64:104-113, Table 2, read on
  # the page image of the PDF Steven L. Shafer supplied on 2026-12-30: three
  # awake men of 80, 75 and 80 kg, aged 34, 35 and 52, given 1 g/kg of 20%
  # mannitol over 4 minutes.  The arterial osmolality was 299 mOsm/kg before
  # and 335, 334, 325, 322, 319, 308, 308 and 309 at 1, 2, 3, 5, 8, 15, 30
  # and 37 minutes on a clock the Methods start one minute after the infusion
  # began; the abstract and the figures say "after infusion", and the
  # osmolality was already falling at the third sample, so the page gives the
  # model on both readings.  The measured values are the paper's and are not
  # computed here; the model's are.
  page <- helpReadMarkdown("scenarios/mannitol-bolus")
  s <- helpScenarioById("mannitol-bolus")
  baseline <- 299
  measured <- c(335, 334, 325, 322, 319, 308, 308, 309) - baseline
  clock <- c(1, 2, 3, 5, 8, 15, 30, 37)
  weight <- mean(c(80, 75, 80)); age <- mean(c(34, 35, 52))
  expect_quoted(c(weight, age), c(78, 40), digits = 0)
  # 1 g/kg in 4 minutes, as a rate and its stop
  bolus <- mannitolRows(c("mannitol", 0, 15, "g/kg/hr"), c("mannitol", 4, 0, "g/kg/hr"))
  expect_equal(15 * 4 / 60, 1)
  rise <- function(at, height = 176)
    mannitolOsmolality(s, at, doses = bolus,
                       patient = list(weight = weight, height = height, age = age,
                                      osmolality = baseline)) - baseline
  fromStart <- rise(clock + 1)      # the Methods' clock
  fromEnd <- rise(clock + 4 + 1)    # the clock one minute after the infusion ends
  expect_quoted(fromStart, c(20.4, 25.4, 29.5, 16.6, 14.1, 12.5, 10.1, 9.2))
  expect_quoted(fromEnd, c(16.6, 15.2, 14.5, 13.8, 13.1, 11.8, 9.6, 8.8))
  # the page's table is those three rows
  tableRow <- function(label, x) sprintf("| %s | %s |", label, paste(x, collapse = " | "))
  expect_match(page, tableRow("Minutes on the paper's clock", clock), fixed = TRUE)
  expect_match(page, tableRow("Measured rise (mOsm/kg)", measured), fixed = TRUE)
  expect_match(page, tableRow("Model, clock from 1 minute after the infusion starts",
                              sprintf("%.1f", fromStart)), fixed = TRUE)
  expect_match(page, tableRow("Model, clock from 1 minute after the infusion ends",
                              sprintf("%.1f", fromEnd)), fixed = TRUE)
  # the model's peak is as the infusion ends, 29.5 against the 36 measured:
  # low by about a fifth
  fine <- seq(0, 12, by = 0.25)
  peak <- rise(fine)
  expect_equal(fine[which.max(peak)], 4)
  expect_quoted(max(peak), 29.5)
  expect_equal(max(measured), 36)
  expect_quoted(1 - max(peak) / max(measured), 0.2, digits = 1)
  expect_match(page, "rose 36 mOsm/kg where the model gives 29.5", fixed = TRUE)
  # 23 and 20 were measured at 5 and 8 minutes where the model gives 13 to 17
  middle <- c(fromStart[clock %in% c(5, 8)], fromEnd[clock %in% c(5, 8)])
  expect_quoted(range(middle), c(13, 17), digits = 0)
  expect_equal(measured[clock %in% c(5, 8)], c(23, 20))
  expect_true(all(measured[clock %in% c(5, 8)] > max(middle) + 3))
  # and from 15 minutes on the two agree within 3.5, on either reading
  late <- clock >= 15
  apart <- abs(c(fromStart[late] - measured[late], fromEnd[late] - measured[late]))
  expect_quoted(max(apart), 3.5)
  # the heights are not given: 170 or 182 cm in place of 176
  expect_quoted(c(max(rise(fine, 170)), max(rise(fine, 182))), c(30.4, 28.8))
  # the spread the page gives for the measured values is Table 2's: the
  # standard deviation of the osmolality at the eight times after the mannitol
  spread <- c(4, 1, 5, 6, 5, 7, 8, 9)
  expect_match(page, sprintf("standard deviation of each measured value is %d to %d mOsm/kg",
                             min(spread), max(spread)), fixed = TRUE)

  # What the papers measured is matched in the sentence that says what it
  # was, which way it went and when: a figure given the wrong direction or the
  # wrong time fails as a wrong figure does (CodeRabbit on pull request 1498).

  # Cote 1979, the six patients before bypass: the fall in mean arterial
  # pressure (per cent and torr) and in total peripheral resistance, the
  # cardiac output before and 60 seconds after, Table 1's seconds to the
  # lowest pressure and back to baseline; and the fall on bypass
  cote <- list(fall = 23, torr = 22, resistance = 38, output = c(3.6, 4.4), lowest = 50, back = 83)
  expect_match(page, sprintf(paste("Their mean arterial pressure fell by %d%% (%d mm Hg) and the total peripheral",
                                   "resistance by %d%%, and the cardiac output rose from %.1f to %.1f L/min with no",
                                   "change in heart rate."),
                             cote$fall, cote$torr, cote$resistance, cote$output[1], cote$output[2]), fixed = TRUE)
  expect_match(page, sprintf(paste("The pressure was lowest %d seconds after the injection and back at its",
                                   "baseline at %d seconds."), cote$lowest, cote$back), fixed = TRUE)
  expect_match(page, "in 7 to 31 seconds, and their pressure fell by 30 to 40%", fixed = TRUE)
  # which the summary gives as nearly a quarter, over within a minute and a half
  expect_true(cote$fall > 20 && cote$fall < 25)
  expect_lt(cote$back, 90)
  expect_match(page, paste("Injected over seconds, an eighth of this dose lowered it by nearly a quarter, and it",
                           "was back within a minute and a half"), fixed = TRUE)
  # the rabbits: equiosmotic glucose against mannitol, the fall in pressure
  # and the share of the cardiac output going to skeletal muscle, from 17%
  rabbits <- list(glucose = c(fall = 34, muscle = 32), mannitol = c(fall = 36, muscle = 31))
  expect_match(page, sprintf(paste("The pressure fell by %d%% after glucose and by %d%% after mannitol, and the share",
                                   "of the cardiac output going to skeletal muscle nearly doubled (from 17%% to",
                                   "%d%%, and from 17%% to %d%%)."),
                             rabbits$glucose[["fall"]], rabbits$mannitol[["fall"]],
                             rabbits$glucose[["muscle"]], rabbits$mannitol[["muscle"]]), fixed = TRUE)

  # Ravussin 1986, Table 2, the three men: the control value, then the eight
  # times of the paper's clock
  pressure <- c(111, 99, 112, 116, 110, 109, 107, 106, 108)
  heart <- c(63, 93, 88, 84, 80, 76, 70, 65, 65)
  venous <- c(2, 8, 11, 11, 10, 8, 6, 4, 3)
  volume <- c(100, 108, 114, 110, 103, 103, 100, 99, 97)
  # the pressure is lowest at the first measurement and back at the next, a
  # minute later
  expect_equal(which.min(pressure), 2)
  expect_gte(pressure[3], pressure[1])
  expect_equal(diff(clock[1:3]), c(1, 1))
  expect_match(page, sprintf(paste("The mean arterial pressure fell from %d to %d mm Hg at the first measurement and",
                                   "had recovered at the next, a minute later."), pressure[1], pressure[2]),
               fixed = TRUE)
  expect_match(page, sprintf("was %d mm Hg lower at one measurement and had recovered at the next, a minute later",
                             pressure[1] - pressure[2]), fixed = TRUE)
  expect_match(page, sprintf(paste("The heart rate rose from %d to %d beats a minute and the central venous pressure",
                                   "from %d to %d mm Hg."), heart[1], max(heart), venous[1], max(venous)),
               fixed = TRUE)
  # the cerebral blood volume, in per cent of its control value
  expect_match(page, sprintf(paste("was %d, %d and %d%% above its baseline at the first three measurements, a minute",
                                   "apart, and within %d%% of it from the next measurement on."),
                             volume[2] - 100, volume[3] - 100, volume[4] - 100, max(abs(volume[5:9] - 100))),
               fixed = TRUE)
  # and Table 1, the five dogs: cerebral blood volume and cerebrospinal fluid
  # pressure on the same clock
  dogVolume <- c(100, 120, 127, 123, 116, 110, 102, 96, 95)
  dogPressure <- c(8, 12, 11, 9, 7, 5, 5, 3, 2)
  expect_match(page, sprintf(paste("the cerebral blood volume rose by %d to %d%%, and the cerebrospinal fluid pressure",
                                   "rose from %d to %d mm Hg at the first measurement before it fell, to %d mm Hg at",
                                   "eight minutes."),
                             min(dogVolume[2:4]) - 100, max(dogVolume) - 100, dogPressure[1], dogPressure[2],
                             dogPressure[1 + which(clock == 8)]), fixed = TRUE)
  expect_equal(which.max(dogPressure), 2)

  # Ravussin 1988, Table 2: baseline, then 2, 5, 10 (as the infusion ended),
  # 15, 20, 30 and 45 minutes from the start of the infusion, in the 24
  # patients whose lumbar cerebrospinal fluid pressure was normal and the 25
  # in whom it was raised
  minutes <- c(0, 2, 5, 10, 15, 20, 30, 45)
  patients <- c(normal = 24, raised = 25)
  arterial <- list(normal = c(89, 83, 84, 91, 91, 92, 92, 92), raised = c(90, 84, 85, 89, 92, 92, 91, 95))
  central <- list(normal = c(3.9, 6.6, 7.8, 8.2, 7.6, 6.6, 5.6, 4.7),
                  raised = c(5.1, 6.9, 7.9, 9.6, 8.3, 7.4, 6.0, 5.5))
  lumbar <- list(normal = c(10.5, 12.8, 13.5, 12.5, 10.9, 9.5, 8.8, 7.5),
                 raised = c(20.8, 18.6, 16.5, 14.4, 12.6, 11.1, 10.0, 9.0))
  for (group in names(patients)) {
    start <- arterial[[group]][1]
    fall <- start - min(arterial[[group]])
    # lowest at two minutes, still lower at five, back as the infusion ended
    expect_equal(minutes[which.min(arterial[[group]])], 2, info = group)
    expect_lt(arterial[[group]][minutes == 5], start)
    expect_lte(abs(arterial[[group]][minutes == 10] - start), 2)
    expect_match(page, sprintf(paste("The mean arterial pressure fell by %.0f%% (%.0f mm Hg). It was lowest two",
                                     "minutes into the infusion, still lower at five minutes, and back at its",
                                     "baseline as the infusion ended."), 100 * fall / start, fall),
                 fixed = TRUE, info = group)
    # the central venous pressure: 4 mm Hg higher at its highest, and still
    # raised at twenty minutes
    expect_lte(abs(max(central[[group]]) - central[[group]][1] - 4), 0.5 + 1e-9)
    expect_gt(central[[group]][minutes == 20], central[[group]][1] + 1)
  }
  expect_match(page, "The central venous pressure rose by 4 mm Hg and stayed raised for twenty minutes.", fixed = TRUE)
  # the cerebrospinal fluid pressure: up in the first five minutes where it
  # was normal, down from the start where it was raised
  expect_true(all(diff(lumbar$raised) < 0))
  expect_match(page, sprintf(paste("In the %d patients of the 1988 study the cerebrospinal fluid pressure rose from",
                                   "%.1f to %.1f mm Hg in the first five minutes in those whose pressure was normal,",
                                   "and fell from the start in those whose pressure was raised"),
                             sum(patients), lumbar$normal[1], lumbar$normal[minutes == 5]), fixed = TRUE)

  # Cote, Greenhow and Marshall, Anesthesiology 1979;50:30-35, read on the
  # page images of the PDF supplied the same day: 0.125 g/kg at 0.016 g/kg a
  # second before bypass, and 0.125 or 0.25 g/kg at 0.017, 0.014 and 0.008
  # on bypass; the zero-time intercept of the rise in osmolality before
  # bypass was 20.1 mOsm/L.
  seconds <- 0.125 / 0.016
  expect_quoted(seconds, 8, digits = 0)
  expect_quoted(range(c(0.125 / 0.017, 0.25 / 0.014, 0.25 / 0.008)), c(7, 31), digits = 0)
  # this scenario's bolus runs in at a fifth of that rate, 0.0033 g/kg a second
  expect_quoted(1 / (5 * 60), 0.0033, digits = 4)
  expect_quoted((1 / (5 * 60)) / 0.016, 0.2, digits = 1)
  # an eighth of this scenario's dose
  expect_equal(0.125 * 8, s$doses$Dose)
  # the model gives 9 mOsm/kg as such an injection ends, in this scenario's man
  injection <- mannitolRows(c("mannitol", 0, 0.016 * 3600, "g/kg/hr"),
                            c("mannitol", seconds / 60, 0, "g/kg/hr"))
  expect_quoted(mannitolOsmolality(s, seconds / 60, doses = injection) - s$patient$osmolality,
                9, digits = 0)
  expect_match(page, "rose 20 mOsm/L after 0.125 g/kg before bypass, where the model gives 9",
               fixed = TRUE)

  # Ravussin 1988 on the craniotomy page: the paragraph gives Table 2's
  # lumbar cerebrospinal fluid pressure at baseline, at 5 minutes, as the
  # infusion ended and at 45 minutes, each in the group and at the time it
  # was measured
  craniotomy <- helpReadMarkdown("scenarios/mannitol-craniotomy-dose")
  paragraph <- regmatches(craniotomy, regexpr("\\*\\*Why no intracranial pressure is predicted\\.\\*\\*[^\n]*",
                                              craniotomy))
  expect_length(paragraph, 1)
  expect_match(paragraph, sprintf("gave 1 g/kg over 10 minutes to %d anesthetized patients", sum(patients)),
               fixed = TRUE)
  expect_match(paragraph, sprintf(paste("In the %d whose pressure was raised (a mean of %.1f mm Hg) it fell from the",
                                        "start: %.1f mm Hg at 5 minutes, %.1f as the infusion ended and %.1f at 45",
                                        "minutes."),
                                  patients[["raised"]], lumbar$raised[1], lumbar$raised[minutes == 5],
                                  lumbar$raised[minutes == 10], lumbar$raised[minutes == 45]), fixed = TRUE)
  expect_match(paragraph, sprintf(paste("In the %d whose pressure was normal (%.1f mm Hg) it rose first, to %.1f at 5",
                                        "minutes, was still %.1f as the infusion ended, and was below its baseline",
                                        "from 20 minutes, reaching %.1f at 45 minutes."),
                                  patients[["normal"]], lumbar$normal[1], lumbar$normal[minutes == 5],
                                  lumbar$normal[minutes == 10], lumbar$normal[minutes == 45]), fixed = TRUE)
  # above its baseline until 15 minutes, and below it from 20
  expect_true(all(lumbar$normal[minutes > 0 & minutes < 20] > lumbar$normal[1]))
  expect_true(all(lumbar$normal[minutes >= 20] < lumbar$normal[1]))
  # Figure 5: the change in the first five minutes against the starting
  # pressure is y = 7.914 - 0.548 x with r = 0.79, which is zero at 14.4 mm Hg
  expect_match(paragraph, sprintf(paste("the change in the first five minutes followed the starting pressure (r =",
                                        "0.79): a rise when it started below about %.0f mm Hg and a fall when it",
                                        "started above."), 7.914 / 0.548), fixed = TRUE)
  # and the fall each group stands for, from baseline to 45 minutes
  expect_match(paragraph, sprintf(paste("stands for a fall of %.0f mm Hg in one patient and, after a brief rise,",
                                        "of %.0f in another"),
                                  lumbar$raised[1] - lumbar$raised[minutes == 45],
                                  lumbar$normal[1] - lumbar$normal[minutes == 45]), fixed = TRUE)
  # neither page rests on an abstract any more
  for (id in c("mannitol-bolus", "mannitol-craniotomy-dose"))
    expect_false(grepl("abstract", gsub("abstract and figures", "", helpReadMarkdown(paste0("scenarios/", id)),
                                        fixed = TRUE), fixed = TRUE), info = id)
})

test_that("the hover reads an osmolality to a tenth, so the bolus's peak is 316 and not 320", {
  # Two significant figures, the hover's rule for a concentration, are the
  # nearest 10 mOsm/kg of an osmolality: the bolus's peak, 316 on its page,
  # read "320", the top of the band (Devin's browser check of PR 1485,
  # 2026-12-30).  An osmotic agent's panel takes four.
  # an entry that carries the osmotic block, as the app's entries do
  osmotic <- list(osmotic = list(baseline = 290, fraction = mannitolFraction))
  expect_identical(hoverConcentrationDigits(osmotic), HOVER_OSMOLALITY_DIGITS)
  expect_identical(HOVER_OSMOLALITY_DIGITS, 4)
  # under normalization the number is a per cent of the peak: two, as before
  expect_identical(hoverConcentrationDigits(osmotic, "Peak plasma"), HOVER_CONCENTRATION_DIGITS)
  # every other drug keeps two
  expect_identical(hoverConcentrationDigits(list(Drug = "propofol")), 2)
  expect_identical(hoverConcentrationDigits(NULL), 2)

  # in the app: the scenario's dose, and the hover at the peak and an hour on
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "120",
      plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
      weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 50, ageUnit = "1",
      sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
      osmolality = 290
    )
    dt <- doseTableInit
    dt[1, ] <- list("mannitol", "0", "1", "g/kg over 5 min")
    dt[2, ] <- list("propofol", "0", "100", "mg")
    dt[3:6, ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    # the app's own entries: mannitol's carries the block, propofol's none
    expect_identical(hoverConcentrationDigits(drugs()$mannitol), 4)
    expect_identical(hoverConcentrationDigits(drugs()$propofol), 2)
    shown <- plotResultsReactive()
    hoverAt <- function(drug, x) {
      wrap <- as.character(shown$Wrap[shown$Drug == drug])[1]
      text <- xy_str(list(x = x, y = 1, panelvar1 = wrap))
      list(text = text, value = as.numeric(sub("^.*C[ep]: ([^ ]+) .*$", "\\1", text)))
    }
    peak <- hoverAt("mannitol", 5)
    expect_match(peak$text, "mannitol Cp: 316 mOsm/kg", fixed = TRUE)
    expect_quoted(peak$value, 316.0, 1)
    # an hour after the start the page's 7.5 above 290, where two figures read 300
    later <- hoverAt("mannitol", 60)
    expect_quoted(later$value, 297.5, 1)
    expect_equal(later$value, signif(hoverConcentration(drugs()$mannitol$results, 60)$value, 4))
    # propofol beside it still reads two figures
    p <- hoverAt("propofol", 2)
    expect_equal(p$value, signif(hoverConcentration(drugs()$propofol$results, 2)$value, 2))
    expect_false(isTRUE(all.equal(
      p$value, signif(hoverConcentration(drugs()$propofol$results, 2)$value, 4))))
  })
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
  # one 100 g bag: capped, and still above the 60 kg woman's rise
  expect_quoted(grams(100), 19.4); expect_quoted(grams(100) + b, 309.4)
  expect_quoted(100 / 120, 0.83, digits = 2)
  expect_gt(grams(100), max(lean) - b)
  # and in a 105 kg, 180 cm man, where the bag is about a gram per kilogram
  largeMan <- list(weight = 105, height = 180, sex = SEX_MALE)
  expect_quoted(max(mannitolOsmolality(s, at, doses = mannitolRows(c("mannitol", 0, 100, "g over 30 min")),
                                       patient = largeMan)) - b, 15.8)
  expect_quoted(max(mannitolOsmolality(s, at, patient = largeMan)) - b, 16.6)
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
  # the first peak hardly notices the kidneys; what is left before the next dose does
  expect_quoted(c(peaks[1], mannitolOsmolality(s, 30, patient = list(creatinine = NA))), c(299.1, 298.7))
  expect_quoted(mannitolOsmolality(s, 6 * hour - 1, patient = list(creatinine = NA)) - b, 2.2)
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
