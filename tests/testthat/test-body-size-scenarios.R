# Three teaching scenarios on how body size enters a model (R/help-scenarios.R):
#
#   dexmedetomidine-obesity        normal fat mass in a model that estimated
#                                  the share of fat that counts (Morse 2020)
#   busulfan-size-and-maturation   size to the three-quarter power, then a
#                                  maturation in postmenstrual age (McCune 2014)
#   same-fat-free-mass             a 99.2 kg woman with the reference man's
#                                  fat-free mass, on two models stanpumpR scales
#
# They were written for the authors of the fat-free mass and normal fat mass
# methods to try, so their pages are read by the people best placed to find a
# wrong number on one.  Every number a page quotes is recomputed here from the
# scenario as it loads, and the page is held to print it, so a change to a
# model, to the scaling or to a page that moves one fails here.  A number is
# held to half a unit of the last figure the page prints.  The fat-free mass,
# the normal fat mass and busulfan's size and maturation are written out again
# below rather than read from the functions that produced the pages' numbers.
#
# Drafted by Claude Code, 2027-01-02, at the request of Steven L. Shafer.

sizeNoEvents <- data.frame(Time = numeric(0), Event = character(0), stringsAsFactors = FALSE)
sizePage <- function(id) helpReadMarkdown(paste0("scenarios/", id))

# Janmahasatian 2005's adult equations and Al-Sallami 2015's maturation
sizeAdultFFM <- function(weight, height, male) {
  bmi <- weight / (height / 100)^2
  if (male) 9270 * weight / (6680 + 216 * bmi) else 9270 * weight / (8780 + 244 * bmi)
}
sizeMaturation <- function(age, male) {
  if (male) 0.88 + 0.12 / (1 + (age / 13.4)^(-12.7)) else 1.11 - 0.11 / (1 + (age / 7.1)^(-1.1))
}
sizeFFM <- function(weight, height, age, male) sizeMaturation(age, male) * sizeAdultFFM(weight, height, male)
sizeNFM <- function(ffm, weight, ffat) ffm + ffat * (weight - ffm)

# One scenario's drugs on a grid of minutes, for its patient with any of
# weight, height, age and sex replaced, and its doses unless others are given
sizeRun <- function(id, grid, patient = list(), doses = NULL, ...) {
  s <- helpScenarioById(id)
  p <- utils::modifyList(s$patient[c("weight", "height", "age", "sex")], patient)
  if (is.null(doses)) doses <- s$doses
  r <- suppressMessages(withOutputTimes(grid, simulateDrugsWithCovariates(
    doses, sizeNoEvents, p$weight, p$height, p$age, p$sex, s$options$maximum, FALSE, ...)))
  lapply(r, function(x) x$wide[match(grid, x$wide$Time), ])
}
sizePK <- function(drug, weight, height, age, sex, ...) {
  suppressMessages(getDrugPK(drug, weight, height, age, sex, ...))$PK$default
}
# When a series falls below a level after a time, by linear interpolation
sizeBelow <- function(grid, y, level, after) {
  j <- which(grid > after & y < level)[1]
  grid[j - 1] + (y[j - 1] - level) / (y[j - 1] - y[j]) * (grid[j] - grid[j - 1])
}
# The value is the one quoted, to half a unit of the last figure printed, and
# the page prints the words that quote it
sizeOnPage <- function(page, value, quoted, digits, text) {
  expect_true(abs(value - quoted) < 0.51 * 10^-digits,
              info = paste("computed", format(value, digits = 8), "quoted", format(quoted), "in:", text))
  expect_match(page, text, fixed = TRUE, info = text)
}

SIZE_SCENARIOS <- c("dexmedetomidine-obesity", "busulfan-size-and-maturation", "same-fat-free-mass")

test_that("the three scenarios load, and each page links the other two", {
  defaults <- getDrugDefaultsGlobal()
  for (id in SIZE_SCENARIOS) {
    expect_length(helpScenarioCheck(helpScenarioById(id), defaults), 0)
    page <- sizePage(id)
    for (other in setdiff(SIZE_SCENARIOS, id)) {
      expect_match(page, sprintf("(help:scenarios/%s)", other), fixed = TRUE, info = paste(id, other))
    }
    expect_match(page, "(help:cautions)", fixed = TRUE, info = id)
  }
})

# --- dexmedetomidine-obesity --------------------------------------------------

test_that("dexmedetomidine in obesity: the patient, the doses and the sizes are the page's", {
  id <- "dexmedetomidine-obesity"
  s <- helpScenarioById(id)
  page <- sizePage(id)
  expect_equal(unlist(s$patient[c("age", "weight", "height")]), c(age = 40, weight = 120, height = 170))
  expect_identical(s$patient$sex, SEX_MALE)
  expect_equal(s$doses$Time, c(0, 10, 240))
  expect_equal(s$doses$Dose, c(6, 0.5, 0))
  expect_true(all(s$doses$Units == "mcg/kg/hr"))
  # 6 mcg/kg/h for 10 minutes is 1 mcg/kg, 120 mcg; then 60 mcg/h
  sizeOnPage(page, 6 * 10 / 60 * 120, 120, 0, "1 mcg/kg over 10 minutes, which is 120 mcg")
  sizeOnPage(page, 0.5 * 120, 60, 0, "0.5 mcg/kg/h, which is 60 mcg/h")
  # the infusion stops four hours after the start, so the rate ran for 230 minutes
  expect_match(page, "which is 60 mcg/h, until four hours after the start", fixed = TRUE)

  ffm <- sizeFFM(120, 170, 40, TRUE)
  lean <- sizeFFM(70, 170, 40, TRUE)
  sizeOnPage(page, ffm, 71.1, 1, "His fat-free mass is 71.1 kg and his fat 48.9 kg.")
  sizeOnPage(page, 120 - ffm, 48.9, 1, "His fat-free mass is 71.1 kg and his fat 48.9 kg.")
  sizeOnPage(page, sizeNFM(ffm, 120, 0.293), 85.4, 1, "48.9 = 85.4 kg")
  sizeOnPage(page, lean, 54.5, 1, "fat-free mass is 54.5 kg and normal fat mass 59.0 kg")
  sizeOnPage(page, sizeNFM(lean, 70, 0.293), 59.0, 1, "fat-free mass is 54.5 kg and normal fat mass 59.0 kg")
  expect_equal(ffmAlSallami(120, 170, 40, SEX_MALE), ffm)
  expect_equal(DEXMEDETOMIDINE_FFAT_V, 0.293)

  heavy <- sizePK("dexmedetomidine", 120, 170, 40, SEX_MALE)
  light <- sizePK("dexmedetomidine", 70, 170, 40, SEX_MALE)
  vss <- function(p) p$v1 + p$v2 + p$v3
  sizeOnPage(page, 100 * (120 / 70 - 1), 71, 0, "his dose, is 71% larger")
  sizeOnPage(page, 100 * (vss(heavy) / vss(light) - 1), 45, 0, "His volumes are 45% larger")
  sizeOnPage(page, vss(heavy), 177, 0, "(177 L against 123 L at steady state)")
  sizeOnPage(page, vss(light), 123, 0, "(177 L against 123 L at steady state)")
  sizeOnPage(page, 100 * (heavy$cl1 / light$cl1 - 1), 22, 0, "his clearance 22% larger")
  sizeOnPage(page, heavy$cl1, 1.05, 2, "(1.05 against 0.86 L/min)")
  sizeOnPage(page, light$cl1, 0.86, 2, "(1.05 against 0.86 L/min)")
  # the model's own terms: volumes on normal fat mass, clearance on fat-free
  # mass to the three-quarter power (the maturation is the same at one age)
  expect_equal(vss(heavy) / vss(light), sizeNFM(ffm, 120, 0.293) / sizeNFM(lean, 70, 0.293))
  expect_equal(heavy$cl1 / light$cl1, (ffm / lean)^0.75)
  sizeOnPage(page, 100 * (ffm / lean - 1), 30, 0, "Fat-free mass alone would make his volumes 30% larger")
  sizeOnPage(page, heavy$cl1 / light$cl1, 1.22, 2, "times 1.22, the ratio of the two clearances")
  # the maturation at 40 years, postmenstrual age over (TM50 + postmenstrual age)
  pma <- 40 + 52 * 40
  sizeOnPage(page, pma / (DEXMEDETOMIDINE_TM50 + pma), 0.98, 2, "which is 0.98 at 40 years")
})

test_that("dexmedetomidine in obesity: the curves are the page's", {
  id <- "dexmedetomidine-obesity"
  page <- sizePage(id)
  grid <- seq(0, 480, by = 0.5)
  at <- function(x, minutes) x[["Effect Site"]][match(minutes, grid)]
  heavy <- sizeRun(id, grid)$dexmedetomidine
  light <- sizeRun(id, grid, list(weight = 70))$dexmedetomidine
  sizeOnPage(page, max(heavy[["Effect Site"]]), 1.03, 2, "peaks at 1.03 ng/mL, against 0.76 in the lean man")
  sizeOnPage(page, max(light[["Effect Site"]]), 0.76, 2, "peaks at 1.03 ng/mL, against 0.76 in the lean man")
  sizeOnPage(page, at(heavy, 240), 0.82, 2, "At four hours it is 0.82 against 0.61")
  sizeOnPage(page, at(light, 240), 0.61, 2, "At four hours it is 0.82 against 0.61")
  expect_match(page, "a peak of 0.76 ng/mL and 0.61 at four hours", fixed = TRUE)

  # steady state is the rate over the clearance: mcg/h over L/min, in ng/mL
  css <- function(rate, weight, height = 170, sex = SEX_MALE) {
    rate * weight / 60 / sizePK("dexmedetomidine", weight, height, 40, sex)$cl1
  }
  sizeOnPage(page, css(0.5, 120), 0.96, 2, "he would settle at 0.96 ng/mL against 0.68")
  sizeOnPage(page, css(0.5, 70), 0.68, 2, "he would settle at 0.96 ng/mL against 0.68")
  sizeOnPage(page, 100 * (css(0.5, 120) / css(0.5, 70) - 1), 40, 0, "which is 40% higher")
  band <- getDrugDefaultsGlobal()
  band <- band[band$Drug == "dexmedetomidine", c("Lower", "Upper")]
  expect_equal(unlist(band, use.names = FALSE), c(0.4, 0.8))
  expect_match(page, "the shaded band (0.4 to 0.8 ng/mL)", fixed = TRUE)
  expect_true(css(0.5, 120) > band$Upper && css(0.5, 70) < band$Upper)

  sizeOnPage(page, sizeBelow(grid, heavy[["Effect Site"]], 0.4, 240) - 240, 90, 0,
             "falls below 0.4 ng/mL in 90 minutes, and the lean man's in 47")
  sizeOnPage(page, sizeBelow(grid, light[["Effect Site"]], 0.4, 240) - 240, 47, 0,
             "falls below 0.4 ng/mL in 90 minutes, and the lean man's in 47")

  # the plot draws the effect-site line the page quotes, and the plasma dashed
  s <- helpScenarioById(id)
  expect_identical(s$options$effectsiteLinetype, "solid")
  expect_identical(s$options$plasmaLinetype, "dashed")
})

test_that("dexmedetomidine in obesity: the steps to try are the page's", {
  id <- "dexmedetomidine-obesity"
  page <- sizePage(id)
  grid <- seq(0, 480, by = 1)
  at <- function(x, minutes) x[["Effect Site"]][match(minutes, grid)]
  heavy <- sizeRun(id, grid)$dexmedetomidine
  light <- sizeRun(id, grid, list(weight = 70))$dexmedetomidine

  # the lower rate
  doses <- helpScenarioById(id)$doses
  doses$Dose[2] <- 0.36
  lower <- sizeRun(id, grid, doses = doses)$dexmedetomidine
  sizeOnPage(page, 0.36 * 120, 43, 0, "0.36 mcg/kg/h**, which is 43 mcg/h")
  sizeOnPage(page, at(lower, 240), 0.63, 2, "now reads 0.63 ng/mL, close to the lean man's 0.61")
  sizeOnPage(page, 0.5 * 70, 35, 0, "the lean man's 35 mcg/h times 1.22")

  # the switch changes nothing: the model carries its own size terms
  off <- sizeRun(id, grid, adjustToFFM = FALSE)$dexmedetomidine
  expect_identical(off[["Effect Site"]], heavy[["Effect Site"]])
  expect_match(page, "Nothing changes. This model carries its own size terms", fixed = TRUE)

  # a woman of the same weight, 160 cm.  The step before left the infusion at
  # 0.36, and her numbers are at the scenario's 0.5, so the step says to put it
  # back (a reader follows the steps in order)
  expect_match(page, "Put the infusion back to 0.5 mcg/kg/h, then change the sex to female and the height to 160 cm", fixed = TRUE)
  woman <- sizeRun(id, grid, list(height = 160, sex = SEX_FEMALE))$dexmedetomidine
  pk <- sizePK("dexmedetomidine", 120, 160, 40, SEX_FEMALE)
  sizeOnPage(page, sizeFFM(120, 160, 40, FALSE), 55.8, 1, "Her fat-free mass is 55.8 kg")
  sizeOnPage(page, pk$cl1, 0.87, 2, "her clearance is 0.87 L/min")
  sizeOnPage(page, at(woman, 240), 0.97, 2, "her effect site reads 0.97 ng/mL")
  sizeOnPage(page, 0.5 * 120 / 60 / pk$cl1, 1.15, 2, "at steady state it would be 1.15")
  expect_true(at(light, 240) < at(heavy, 240) && at(heavy, 240) < at(woman, 240))
})

test_that("the table of fat shares is the models'", {
  page <- sizePage("dexmedetomidine-obesity")
  expect_match(page, "| Dexmedetomidine | Morse 2020 | 0, fixed | 0.293 |", fixed = TRUE)
  expect_match(page, sprintf("| [Busulfan](help:drugs/busulfan) | McCune 2014 | %s | %s |",
                             BUSULFAN_MCCUNE$ffatCL, BUSULFAN_MCCUNE$ffatV), fixed = TRUE)
  expect_match(page, sprintf("| [Ibuprofen](help:drugs/ibuprofen) | Morse 2022 | %s | %s |",
                             IBUPROFEN_FFAT_CL, IBUPROFEN_FFAT_V), fixed = TRUE)
  expect_match(page, sprintf("| [Acetaminophen](help:drugs/acetaminophen) | Morse 2022 | %s | 1, fixed |",
                             ACETAMINOPHEN_FFAT_CL), fixed = TRUE)
  expect_equal(c(BUSULFAN_MCCUNE$ffatCL, BUSULFAN_MCCUNE$ffatV), c(0.509, 0.203))
  expect_equal(c(IBUPROFEN_FFAT_CL, IBUPROFEN_FFAT_V, ACETAMINOPHEN_FFAT_CL), c(0.863, 0.718, 0.816))
  # three of the four count half or more of the fat toward clearance
  expect_equal(sum(c(0, BUSULFAN_MCCUNE$ffatCL, IBUPROFEN_FFAT_CL, ACETAMINOPHEN_FFAT_CL) >= 0.5), 3)
  expect_match(page, "for three of these four drugs half or more of the fat counts toward clearance", fixed = TRUE)
  # what the page says of acetaminophen's volumes: total weight with the switch
  # off, as published, and fat-free mass with it on
  v1 <- function(weight, adjust) sizePK("acetaminophen", weight, 170, 40, SEX_MALE, adjustToFFM = adjust)$v1
  expect_equal(v1(120, FALSE) / v1(70, FALSE), 120 / 70)
  expect_equal(v1(120, TRUE) / v1(70, TRUE), sizeFFM(120, 170, 40, TRUE) / sizeFFM(70, 170, 40, TRUE))
})

# --- busulfan-size-and-maturation ---------------------------------------------

# McCune 2014 as its page describes it, written out: Janmahasatian's fat-free
# mass in the form the paper states, normal fat mass with 0.509 of the fat for
# clearance, the three-quarter power of that over 62 kg, and a maturation in
# postmenstrual age that is half complete at 45.7 weeks (Hill 2.3)
busulfanPageFFM <- function(weight, height) {
  h2 <- (height / 100)^2
  42.92 * h2 * weight / (30.93 * h2 + weight)      # male
}
busulfanPageSize <- function(weight, height) {
  (sizeNFM(busulfanPageFFM(weight, height), weight, 0.509) / 62)^0.75
}
busulfanPageMaturation <- function(pma) pma^2.3 / (45.7^2.3 + pma^2.3)
# mL/min/kg from L/h
perKg <- function(litresPerHour, weight) 1000 * litresPerHour / 60 / weight

test_that("busulfan in an infant: the patient, the dose and the two steps are the page's", {
  id <- "busulfan-size-and-maturation"
  s <- helpScenarioById(id)
  page <- sizePage(id)
  expect_equal(unlist(s$patient[c("age", "weight", "height")]), c(age = 0.5, weight = 7.9, height = 68))
  expect_identical(s$patient$sex, SEX_MALE)
  expect_null(s$patient$gestationalAge)
  expect_equal(s$doses$Dose, c(0.4, 0))
  expect_equal(s$doses$Time, c(0, 120))
  expect_true(all(s$doses$Units == "mg/kg/hr"))
  sizeOnPage(page, 0.4 * 2 * 7.9, 6.3, 1, "0.8 mg/kg over two hours, which is 6.3 mg")
  expect_match(busulfan(70, 170, 40, SEX_MALE)$reference, "1,610 patients, 0.1-66 years", fixed = TRUE)
  expect_match(page, "1,610 transplant recipients aged 0.1 to 66 years", fixed = TRUE)

  # size
  ffm <- busulfanPageFFM(7.9, 68)
  sizeOnPage(page, ffm, 7.1, 1, "The boy's fat-free mass is 7.1 kg, so his normal fat mass is 7.5 kg")
  sizeOnPage(page, sizeNFM(ffm, 7.9, 0.509), 7.5, 1, "The boy's fat-free mass is 7.1 kg, so his normal fat mass is 7.5 kg")
  size <- busulfanPageSize(7.9, 68)
  sizeOnPage(page, size, 0.205, 3, "Size alone gives him 0.205 of that, 2.34 L/h")
  sizeOnPage(page, 11.4 * size, 2.34, 2, "Size alone gives him 0.205 of that, 2.34 L/h")
  sizeOnPage(page, perKg(11.4 * size, 7.9), 4.9, 1, "Per kilogram that is 4.9 mL/min/kg, where a man of 70 kg has 2.7")
  sizeOnPage(page, perKg(11.4 * busulfanPageSize(70, 170), 70), 2.7, 1,
             "Per kilogram that is 4.9 mL/min/kg, where a man of 70 kg has 2.7")
  expect_equal(c(BUSULFAN_MCCUNE$cl, BUSULFAN_MCCUNE$nfmCL, BUSULFAN_MCCUNE$tm50, BUSULFAN_MCCUNE$hill),
               c(11.4, 62, 45.7, 2.3))

  # maturation
  sizeOnPage(page, postmenstrualAge(0.5, NULL), 66, 0, "his postmenstrual age is 66 weeks")
  sizeOnPage(page, 45.7 * 9^(1 / 2.3), 119, 0, "90% complete at 119 weeks")
  sizeOnPage(page, (45.7 * 9^(1 / 2.3) - 40) / 52, 1.5, 1, "a year and a half after a term birth")
  sizeOnPage(page, busulfanPageMaturation(66), 0.70, 2, "At 66 weeks it is 0.70")
  cl <- 60 * sizePK("busulfan", 7.9, 68, 0.5, SEX_MALE)$cl1
  expect_equal(cl, 11.4 * size * busulfanPageMaturation(66))
  sizeOnPage(page, cl, 1.63, 2, "1.63 L/h, or 3.4 mL/min/kg")
  sizeOnPage(page, perKg(cl, 7.9), 3.4, 1, "1.63 L/h, or 3.4 mL/min/kg")
})

test_that("busulfan in an infant: every row of the table is the model's", {
  page <- sizePage("busulfan-size-and-maturation")
  patients <- list(
    list("5 weeks", 0.1, 4.5, 55),
    list("6 months", 0.5, 7.9, 68),
    list("2 years", 2, 12.5, 87),
    list("5 years", 5, 18.5, 110),
    list("10 years", 10, 32, 138),
    list("40 years", 40, 70, 170)
  )
  perKilogram <- numeric(0)
  volumePerKg <- numeric(0)
  for (p in patients) {
    age <- p[[2]]; weight <- p[[3]]; height <- p[[4]]
    pma <- 40 + 52 * age
    pk <- sizePK("busulfan", weight, height, age, SEX_MALE)
    sizeAlone <- perKg(11.4 * busulfanPageSize(weight, height), weight)
    clearance <- perKg(60 * pk$cl1, weight)
    # the model is the two steps the page describes
    expect_equal(clearance, sizeAlone * busulfanPageMaturation(pma), info = p[[1]])
    row <- sprintf("| %s, %s kg, %s cm | %s | %.2f | %.1f | %.1f |", p[[1]], format(weight), format(height),
                   format(round(pma), big.mark = ","), busulfanPageMaturation(pma), sizeAlone, clearance)
    expect_match(page, row, fixed = TRUE, info = row)
    perKilogram <- c(perKilogram, clearance)
    volumePerKg <- c(volumePerKg, (pk$v1 + pk$v2) / weight)
  }
  # the toddler has the most clearance per kilogram, and the page's two ranges
  expect_equal(which.max(perKilogram), 3)
  expect_match(page, "Together they put the highest clearance per kilogram in the toddler", fixed = TRUE)
  sizeOnPage(page, min(volumePerKg), 0.61, 2, "between 0.61 and 0.71 L/kg")
  sizeOnPage(page, max(volumePerKg), 0.71, 2, "between 0.61 and 0.71 L/kg")
  expect_equal(max(perKilogram) / min(perKilogram), 1.5, tolerance = 0.02)
  expect_match(page, "the clearance per kilogram varies by half", fixed = TRUE)
  expect_equal(c(BUSULFAN_MCCUNE$ffatCL, BUSULFAN_MCCUNE$ffatV), c(0.509, 0.203))
  expect_match(page, "0.509 for clearance and 0.203 for the volumes", fixed = TRUE)
})

test_that("busulfan in an infant: the curves and the steps to try are the page's", {
  id <- "busulfan-size-and-maturation"
  page <- sizePage(id)
  grid <- seq(0, 480, by = 1)
  plasma <- function(...) sizeRun(id, grid, ...)$busulfan$Plasma
  at <- function(y, minutes) y[match(minutes, grid)]
  adult <- list(age = 40, weight = 70, height = 170)

  boy <- plasma()
  man <- plasma(adult)
  expect_equal(grid[which.max(boy)], 120)
  sizeOnPage(page, max(boy), 894, 0, "894 ng/mL when the infusion ends and 257 ng/mL four hours later")
  sizeOnPage(page, at(boy, 360), 257, 0, "894 ng/mL when the infusion ends and 257 ng/mL four hours later")
  sizeOnPage(page, max(man), 1041, 0, "gives 1,041 and 338")
  sizeOnPage(page, at(man, 360), 338, 0, "gives 1,041 and 338")
  sizeOnPage(page, 100 * (1 - at(boy, 360) / at(man, 360)), 24, 0, "the boy's concentration is 24% below the man's")
  expect_match(page, "1,041 ng/mL at the end of the infusion and 338 four hours later", fixed = TRUE)

  # born at 28 weeks
  early <- plasma(gestationalAge = 28)
  sizeOnPage(page, postmenstrualAge(0.5, 28), 54, 0, "His postmenstrual age is now 54 weeks and his maturation 0.59")
  sizeOnPage(page, busulfanPageMaturation(54), 0.59, 2, "His postmenstrual age is now 54 weeks and his maturation 0.59")
  sizeOnPage(page, 60 * sizePK("busulfan", 7.9, 68, 0.5, SEX_MALE, gestationalAge = 28)$cl1, 1.39, 2,
             "his clearance falls from 1.63 to 1.39 L/h")
  sizeOnPage(page, at(early, 360), 321, 0, "his concentration is 321 ng/mL where it was 257")
  expect_equal(GESTATIONAL_AGE_TERM, 40)
  expect_match(page, "blank means a term birth, 40 weeks", fixed = TRUE)
  # the field is there to be filled in: busulfan reads it
  expect_true("gestationalAge" %in% names(formals(busulfan)))

  # two years old
  toddler <- plasma(list(age = 2, weight = 12.5, height = 87))
  sizeOnPage(page, perKg(60 * sizePK("busulfan", 12.5, 87, 2, SEX_MALE)$cl1, 12.5), 4.1, 1,
             "the most clearance per kilogram, 4.1 mL/min/kg")
  sizeOnPage(page, at(toddler, 360), 195, 0, "his concentration is 195 ng/mL, 42% below the man's 338")
  sizeOnPage(page, 100 * (1 - at(toddler, 360) / at(man, 360)), 42, 0,
             "his concentration is 195 ng/mL, 42% below the man's 338")

  # the label's 1.1 mg/kg for a child of 12 kg or less, as 0.55 mg/kg/hr for two hours
  doses <- helpScenarioById(id)$doses
  doses$Dose[1] <- 0.55
  sizeOnPage(page, 0.55 * 2, 1.1, 1, "gives 1.1 mg/kg to children of 12 kg or less")
  sizeOnPage(page, at(plasma(doses = doses), 360), 354, 0, "the concentration is 354 ng/mL, close to the man's 338")

  # the switch changes nothing
  expect_identical(plasma(adjustToFFM = FALSE), boy)

  # the fall in clearance during a course, and a plot that draws plasma alone
  expect_equal(100 * (1 - BUSULFAN_MCCUNE$courseFactor), c(6.8, 8.1))
  expect_equal(BUSULFAN_MCCUNE$courseAfter, c(6, 36) * 60)
  expect_match(page, "by 6.8% from six hours after the first dose of a course and by 8.1% from 36 hours", fixed = TRUE)
  s <- helpScenarioById(id)
  expect_identical(s$options$plasmaLinetype, "solid")
  expect_identical(s$options$effectsiteLinetype, "blank")
  expect_equal(s$options$maximum, 480)
})

# --- same-fat-free-mass -------------------------------------------------------

test_that("one fat-free mass: the two patients' sizes are the page's", {
  id <- "same-fat-free-mass"
  s <- helpScenarioById(id)
  page <- sizePage(id)
  expect_equal(unlist(s$patient[c("age", "weight", "height")]), c(age = 35, weight = 99.2, height = 170))
  expect_identical(s$patient$sex, SEX_FEMALE)
  expect_true(s$patient$adjustToFFM)
  expect_equal(s$doses$Drug, c("midazolam", "sufentanil"))
  expect_equal(s$doses$Dose, c(5, 10))
  expect_equal(s$doses$Units, c("mg", "mcg"))

  her <- sizeFFM(99.2, 170, 35, FALSE)
  his <- sizeFFM(70, 170, 35, TRUE)
  # her weight was chosen so that the two are the same
  expect_equal(her, his, tolerance = 1e-4)
  expect_equal(his, FFM_REFERENCE)
  sizeOnPage(page, her, 54.5, 1, "her fat-free mass, 54.5 kg")
  sizeOnPage(page, 100 * (99.2 / 70 - 1), 42, 0, "She weighs 42% more than he does")
  sizeOnPage(page, 100 * (1 - her / 99.2), 45, 0, "fat is 45% of her weight and 22% of his")
  sizeOnPage(page, 100 * (1 - his / 70), 22, 0, "fat is 45% of her weight and 22% of his")

  # a woman of 70 kg
  light <- sizeFFM(70, 170, 35, FALSE)
  sizeOnPage(page, light, 44.9, 1, "has a fat-free mass of 44.9 kg, 18% less than the man's")
  sizeOnPage(page, 100 * (1 - light / his), 18, 0, "has a fat-free mass of 44.9 kg, 18% less than the man's")
  sizeOnPage(page, light / his, 0.82, 2, "her volumes are 0.82 of his and her clearances 0.86")
  sizeOnPage(page, (light / his)^0.75, 0.86, 2, "her volumes are 0.82 of his and her clearances 0.86")
  sizeOnPage(page, sizeMaturation(35, FALSE), 1.016, 3, "For a woman of 35 that function is 1.016")
  sizeOnPage(page, 100 * (sizeMaturation(35, FALSE) - 1), 1.6, 1, "1.6% above the adult equation's")

  # the library gives the two patients one set of parameters, and the 70 kg
  # woman the factors the page gives
  for (drug in c("midazolam", "sufentanil")) {
    man <- sizePK(drug, 70, 170, 35, SEX_MALE)
    woman <- sizePK(drug, 99.2, 170, 35, SEX_FEMALE)
    small <- sizePK(drug, 70, 170, 35, SEX_FEMALE)
    for (parameter in c("v1", "v2", "v3", "cl1", "cl2", "cl3")) {
      expect_equal(woman[[parameter]], man[[parameter]], tolerance = 1e-4, info = paste(drug, parameter))
    }
    expect_equal(small$v1 / man$v1, light / his, info = drug)
    expect_equal(small$cl1 / man$cl1, (light / his)^0.75, info = drug)
  }
  # the cohorts the page names, and the anchor at midazolam's: a man of its
  # cohort's size gets the published central volume, and the reference man less
  expect_equal(MIDAZOLAM_COHORT$men + MIDAZOLAM_COHORT$women, 5)
  expect_equal(unlist(MIDAZOLAM_COHORT[c("weight", "height", "age")]), c(weight = 77.6, height = 176.7, age = 38.4))
  expect_match(page, "Midazolam's five men averaged 77.6 kg", fixed = TRUE)
  sizeOnPage(page, sizeFFM(77.6, 176.7, 38.4, TRUE), 59.7, 1, "at the 176.7 cm stanpumpR takes for them that is a fat-free mass of 59.7 kg")
  expect_equal(sizePK("midazolam", 77.6, 176.7, 38.4, SEX_MALE)$v1, 3.3)
  expect_match(page, "gets the published values, a central volume of 3.3 L", fixed = TRUE)
  referenceV1 <- sizePK("midazolam", 70, 170, 35, SEX_MALE)$v1
  sizeOnPage(page, referenceV1 / 3.3, 0.91, 2, "get 0.91 of the published volumes: 3.0 L")
  sizeOnPage(page, referenceV1, 3.0, 1, "get 0.91 of the published volumes: 3.0 L")
  expect_equal(referenceV1 / 3.3, his / sizeFFM(77.6, 176.7, 38.4, TRUE))
  expect_equal(MIDAZOLAM_COHORT$women, 0)
  groups <- SUFENTANIL_COHORT$groups
  expect_equal(sum(vapply(groups, function(g) g$men, numeric(1))), 12)
  expect_equal(sum(vapply(groups, function(g) g$women, numeric(1))), 6)
  expect_match(page, "midazolam's is from five men and sufentanil's from 18 patients, 12 men and 6 women", fixed = TRUE)
})

test_that("one fat-free mass: the curves and the steps to try are the page's", {
  id <- "same-fat-free-mass"
  page <- sizePage(id)
  grid <- seq(0, 120, by = 0.1)
  peaks <- function(...) {
    vapply(sizeRun(id, grid, ...), function(x) max(x[["Effect Site"]]), numeric(1))
  }
  man <- list(weight = 70, sex = SEX_MALE)
  her <- peaks()
  his <- peaks(man)
  small <- peaks(list(weight = 70))

  # the same curves, at every time and not only at the peak
  full <- function(...) lapply(sizeRun(id, grid, ...), function(x) x[["Effect Site"]])
  a <- full(); b <- full(man)
  for (drug in names(a)) expect_equal(a[[drug]], b[[drug]], tolerance = 1e-4, info = drug)

  sizeOnPage(page, her[["midazolam"]], 0.155, 3, "peaks at 0.155 mcg/mL and sufentanil's at 0.23 ng/mL in her and in him")
  sizeOnPage(page, her[["sufentanil"]], 0.23, 2, "peaks at 0.155 mcg/mL and sufentanil's at 0.23 ng/mL in her and in him")
  sizeOnPage(page, his[["midazolam"]], 0.155, 3, "The curves do not move: peaks of 0.155 mcg/mL and 0.23 ng/mL")
  sizeOnPage(page, his[["sufentanil"]], 0.23, 2, "The curves do not move: peaks of 0.155 mcg/mL and 0.23 ng/mL")
  sizeOnPage(page, small[["midazolam"]], 0.178, 3, "peak at 0.178 mcg/mL and 0.26 ng/mL in her, 15% and 16% higher")
  sizeOnPage(page, small[["sufentanil"]], 0.26, 2, "peak at 0.178 mcg/mL and 0.26 ng/mL in her, 15% and 16% higher")
  sizeOnPage(page, 100 * (small[["midazolam"]] / his[["midazolam"]] - 1), 15, 0,
             "peak at 0.178 mcg/mL and 0.26 ng/mL in her, 15% and 16% higher")
  sizeOnPage(page, 100 * (small[["sufentanil"]] / his[["sufentanil"]] - 1), 16, 0,
             "peak at 0.178 mcg/mL and 0.26 ng/mL in her, 15% and 16% higher")
  expect_match(page, "to peaks of 0.178 mcg/mL and 0.26 ng/mL", fixed = TRUE)

  # per kilogram: the step before left a woman of 70 kg, so the step names each
  # patient it quotes, and the step after it puts the fixed doses back
  expect_match(page, "and change the sex to male, at 70 kg. He receives", fixed = TRUE)
  expect_match(page, "Now change the sex to female and the weight to 99.2 kg. She receives", fixed = TRUE)
  expect_match(page, "First put the doses back to midazolam 5 mg and sufentanil 10 mcg", fixed = TRUE)
  perKg <- helpDoses(c("midazolam", 0, 0.07, "mg/kg"), c("sufentanil", 0, 0.15, "mcg/kg"))
  herPerKg <- peaks(doses = perKg)
  hisPerKg <- peaks(man, doses = perKg)
  sizeOnPage(page, 0.07 * 70, 4.9, 1, "He receives 4.9 mg and 10.5 mcg")
  sizeOnPage(page, 0.15 * 70, 10.5, 1, "He receives 4.9 mg and 10.5 mcg")
  sizeOnPage(page, 0.07 * 99.2, 6.9, 1, "She receives 6.9 mg and 14.9 mcg")
  sizeOnPage(page, 0.15 * 99.2, 14.9, 1, "She receives 6.9 mg and 14.9 mcg")
  sizeOnPage(page, herPerKg[["midazolam"]], 0.22, 2, "her midazolam peaks at 0.22 mcg/mL")
  sizeOnPage(page, hisPerKg[["midazolam"]], 0.15, 2, "his midazolam peaks at 0.15 mcg/mL")
  # 42% more drug into the same volumes is 42% more concentration
  expect_equal(herPerKg / hisPerKg, c(midazolam = 99.2 / 70, sufentanil = 99.2 / 70), tolerance = 1e-4)
  expect_match(page, "so her concentrations are 42% higher at every time", fixed = TRUE)

  # the doses were chosen so that each curve reaches its shaded band
  band <- getDrugDefaultsGlobal()
  for (drug in c("midazolam", "sufentanil")) {
    expect_gt(his[[drug]], band$Lower[band$Drug == drug])
  }
  expect_match(page, "5 mg and [sufentanil](help:drugs/sufentanil) 10 mcg", fixed = TRUE)

  # with the switch off the published models have no size term: one curve
  off <- list(peaks(adjustToFFM = FALSE), peaks(man, adjustToFFM = FALSE),
              peaks(list(weight = 70), adjustToFFM = FALSE))
  expect_equal(off[[2]], off[[1]])
  expect_equal(off[[3]], off[[1]])
  sizeOnPage(page, off[[1]][["midazolam"]], 0.146, 3, "peaks of 0.146 mcg/mL and 0.25 ng/mL")
  sizeOnPage(page, off[[1]][["sufentanil"]], 0.25, 2, "peaks of 0.146 mcg/mL and 0.25 ng/mL")
})
