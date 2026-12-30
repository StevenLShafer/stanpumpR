# The teaching scenario child-fat-free-mass (R/help-scenarios.R): ketamine and
# midazolam per kilogram in a five-year-old boy, two models fitted in adults
# and scaled to his fat-free mass.  Written for Steven L. Shafer's letter
# asking the authors of the fat-free mass equations (Al-Sallami, Duffull and
# Holford) to comment on how stanpumpR applies them, so its page is read by
# the people best placed to find a wrong number on it.
#
# Every number the page quotes is recomputed here from the scenario as it
# loads, and the page is held to print it, so a change to either model, to
# the scaling or to the page that moves one fails here.  A number is held to
# half a unit of the last figure the page prints.  The fat-free mass is
# written out again below rather than read from ffmAlSallami(), so the page
# is not checked against the function that produced its numbers.
#
# Drafted by Claude Code, 2026-12-30, at the request of Steven L. Shafer.

childScenario <- function() helpScenarioById("child-fat-free-mass")
childPage <- function() helpReadMarkdown("scenarios/child-fat-free-mass")
childNoEvents <- data.frame(Time = numeric(0), Event = character(0), stringsAsFactors = FALSE)
childGrid <- seq(0, 120, by = 0.1)

# Janmahasatian 2005's adult equations, and Al-Sallami 2015's maturation
# function of age that multiplies them
childAdultFFM <- function(weight, height, male) {
  bmi <- weight / (height / 100)^2
  if (male) 9270 * weight / (6680 + 216 * bmi) else 9270 * weight / (8780 + 244 * bmi)
}
childMaturation <- function(age, male) {
  if (male) 0.88 + 0.12 / (1 + (age / 13.4)^(-12.7)) else 1.11 - 0.11 / (1 + (age / 7.1)^(-1.1))
}
childFFM <- function(weight, height, age, male) {
  childMaturation(age, male) * childAdultFFM(weight, height, male)
}

# Effect-site concentrations of the scenario's two drugs on childGrid, for the
# scenario's patient with any of weight, height, age and sex replaced
childEffectSite <- function(patient = list(), adjustToFFM = TRUE, doses = childScenario()$doses) {
  p <- utils::modifyList(childScenario()$patient[c("weight", "height", "age", "sex")], patient)
  r <- suppressMessages(withOutputTimes(childGrid, simulateDrugsWithCovariates(
    doses, childNoEvents, p$weight, p$height, p$age, p$sex, 120, FALSE,
    adjustToFFM = adjustToFFM)))
  lapply(stats::setNames(nm = unique(doses$Drug)), function(d) {
    w <- r[[d]]$wide
    w[["Effect Site"]][match(childGrid, w$Time)]
  })
}
childAt <- function(ce, minutes) ce[match(minutes, childGrid)]
# When the effect site falls below a level after its peak, in minutes
childBelow <- function(ce, level) {
  j <- which(seq_along(ce) > which.max(ce) & ce < level)[1]
  childGrid[j - 1] + (ce[j - 1] - level) / (ce[j - 1] - ce[j]) * (childGrid[j] - childGrid[j - 1])
}
# The model's elimination clearance per kilogram, mL/kg/min
childClearance <- function(drug, weight, height, age, sex) {
  1000 * suppressMessages(getDrugPK(drug, weight, height, age, sex))$PK$default$cl1 / weight
}

# The value is the one quoted, to half a unit of the last figure printed, and
# the page prints the words that quote it
expect_on_page <- function(value, quoted, digits, text) {
  expect_true(abs(value - quoted) < 0.51 * 10^-digits,
              info = paste("computed", format(value, digits = 8), "quoted", format(quoted)))
  expect_match(childPage(), text, fixed = TRUE, info = text)
}

reference <- list(weight = 70, height = 170, age = 35, sex = SEX_MALE)

test_that("the scenario is the patient and the doses its page describes", {
  s <- childScenario()
  expect_length(helpScenarioCheck(s, getDrugDefaultsGlobal()), 0)
  expect_equal(unlist(s$patient[c("age", "weight", "height")]), c(age = 5, weight = 20, height = 110))
  expect_identical(s$patient$sex, SEX_MALE)
  expect_true(s$patient$adjustToFFM)
  expect_equal(s$doses$Drug, c("ketamine", "midazolam"))
  expect_equal(s$doses$Dose, c(1, 0.05))
  expect_equal(s$doses$Units, c("mg/kg", "mg/kg"))
  # 1 mg/kg and 0.05 mg/kg of 20 kg
  expect_match(childPage(), "20 mg and 1 mg", fixed = TRUE)
  # The models' sources, as the page gives them: ten men of 21 to 34 years
  # and five men of 33 to 43 (the headers of R/drugs_ketamine.R and
  # R/drugs_midazolam.R; the cohort the midazolam model is anchored at)
  expect_equal(MIDAZOLAM_COHORT$men + MIDAZOLAM_COHORT$women, 5)
})

test_that("the boy's fat-free mass and factors are the page's", {
  ffm <- childFFM(20, 110, 5, TRUE)
  ref <- childFFM(70, 170, 35, TRUE)
  expect_on_page(ffm, 15.9, 1, "His fat-free mass is 15.9 kg.")
  expect_on_page(childAdultFFM(20, 110, TRUE), 18.1, 1, "gives 18.1 kg")
  expect_on_page(childMaturation(5, TRUE), 0.88, 2, "multiplies that by 0.88")
  expect_on_page(ref, 54.5, 1, "is 54.5 kg")
  expect_on_page(ffm / ref, 0.29, 2, "volumes are 0.29 of the reference man's")
  expect_on_page((ffm / ref)^0.75, 0.40, 2, "clearances 0.40 of them")
  # the library computes the same fat-free mass and applies those factors
  expect_equal(ffmAlSallami(20, 110, 5, SEX_MALE), ffm)
  size <- pkSizeFactors(20, 110, 5, SEX_MALE, TRUE)
  expect_equal(size$volume, ffm / ref)
  expect_equal(size$clearance, (ffm / ref)^0.75)
  # per kilogram against the reference man
  expect_on_page(100 * (ffm / ref * 70 / 20 - 1), 2, 0, "volumes (2% more)")
  expect_on_page(100 * ((ffm / ref)^0.75 * 70 / 20 - 1), 39, 0, "39% more clearance")
  # by weight alone
  expect_on_page(20 / 70, 0.29, 2, "factors of 0.29 and 0.39")
  expect_on_page((20 / 70)^0.75, 0.39, 2, "factors of 0.29 and 0.39")
  expect_on_page(100 * ffm / 20, 80, 0, "80% of his weight")
  expect_on_page(100 * ref / 70, 78, 0, "the man's is 78%")
})

test_that("the clearances per kilogram are the page's", {
  expect_on_page(childClearance("ketamine", 20, 110, 5, SEX_MALE), 20.6, 1, "20.6 mL/kg/min")
  # the source's own value, which the model gives the reference man
  expect_on_page(childClearance("ketamine", 70, 170, 35, SEX_MALE), 14.8, 1, "against the 14.8")
  expect_on_page(childClearance("midazolam", 20, 110, 5, SEX_MALE), 9.9, 1, "9.9 against 7.1")
  expect_on_page(childClearance("midazolam", 70, 170, 35, SEX_MALE), 7.1, 1, "9.9 against 7.1")
})

test_that("the curves with the scaling on are the page's", {
  boy <- childEffectSite()
  man <- childEffectSite(reference)
  expect_on_page(max(boy$ketamine), 2.05, 2, "peaks at 2.05 mcg/mL")
  expect_on_page(max(man$ketamine), 2.58, 2, "peaks at 2.58")
  expect_on_page(childAt(boy$ketamine, 60), 0.14, 2, "0.14 against 0.19")
  expect_on_page(childAt(man$ketamine, 60), 0.19, 2, "0.14 against 0.19")
  expect_on_page(childBelow(boy$ketamine, 0.1), 82, 0, "at 82 minutes against 113")
  expect_on_page(childBelow(man$ketamine, 0.1), 113, 0, "at 82 minutes against 113")
  expect_on_page(max(boy$midazolam), 0.078, 3, "peaks at 0.078 mcg/mL")
  expect_on_page(max(man$midazolam), 0.109, 3, "the man's 0.109")
  # 0.1 mcg/mL is the lower edge of ketamine's band, and midazolam's band is
  # the one the page gives, which the man's peak reaches and the boy's does not
  defaults <- getDrugDefaultsGlobal()
  expect_equal(defaults$Lower[defaults$Drug == "ketamine"], 0.1)
  band <- defaults[defaults$Drug == "midazolam", c("Lower", "Upper")]
  expect_equal(unlist(band, use.names = FALSE), c(0.101, 0.304))
  expect_match(childPage(), "(0.101 to 0.304 mcg/mL)", fixed = TRUE)
  expect_true(max(boy$midazolam) < band$Lower && max(man$midazolam) > band$Lower)
  # the plot draws the effect-site lines the page quotes, and no plasma line
  expect_identical(childScenario()$options$plasmaLinetype, "blank")
  expect_identical(childScenario()$options$effectsiteLinetype, "solid")
})

test_that("with the scaling off, each published model does what the page says", {
  boy <- childEffectSite(adjustToFFM = FALSE)
  man <- childEffectSite(reference, adjustToFFM = FALSE)
  # ketamine is published per kilogram: the boy's curve is the man's
  expect_equal(boy$ketamine, man$ketamine, tolerance = 1e-9)
  expect_on_page(max(boy$ketamine), 2.58, 2, "a peak of 2.58 mcg/mL and 113 minutes above 0.1")
  expect_on_page(childBelow(boy$ketamine, 0.1), 113, 0, "a peak of 2.58 mcg/mL and 113 minutes above 0.1")
  # the reference man's ketamine is the same with the scaling on
  expect_equal(man$ketamine, childEffectSite(reference)$ketamine, tolerance = 1e-9)
  # midazolam is one set of values: the boy's 1 mg in an adult's volumes, so
  # his curve is the man's in the ratio of the doses
  expect_on_page(max(boy$midazolam), 0.029, 3, "the peak falls to 0.029 mcg/mL")
  expect_equal(boy$midazolam, man$midazolam * 20 / 70, tolerance = 1e-9)
})

test_that("the girl, and the two at fifteen, are the page's", {
  boy <- childFFM(20, 110, 5, TRUE)
  girl <- childFFM(20, 110, 5, FALSE)
  expect_on_page(girl, 15.4, 1, "fat-free mass of 15.4 kg")
  expect_on_page(100 * (1 - girl / boy), 3, 0, "3% less than the boy's")
  expect_on_page(childAdultFFM(20, 110, FALSE), 14.5, 1, "14.5 kg against 18.1")
  # "a fifth below him"
  expect_equal(1 - childAdultFFM(20, 110, FALSE) / childAdultFFM(20, 110, TRUE), 0.2, tolerance = 0.01)
  expect_match(childPage(), "a fifth below him", fixed = TRUE)
  expect_on_page(childMaturation(5, FALSE), 1.07, 2, "1.07 for a girl of five")
  expect_on_page(max(childEffectSite(list(sex = SEX_FEMALE))$ketamine), 2.11, 2, "peaks at 2.11 mcg/mL")

  fifteen <- list(age = 15, weight = 55, height = 168)
  boy15 <- childFFM(55, 168, 15, TRUE)
  girl15 <- childFFM(55, 168, 15, FALSE)
  expect_match(childPage(), "15 years, 55 kg and 168 cm", fixed = TRUE)
  expect_on_page(boy15, 45.7, 1, "is 45.7 kg")
  expect_on_page(girl15, 38.9, 1, "the girl's 38.9 kg")
  expect_on_page(100 * (1 - girl15 / boy15), 15, 0, "15% less")
  expect_on_page(max(childEffectSite(fifteen)$ketamine), 2.35, 2, "2.35 mcg/mL in him")
  expect_on_page(max(childEffectSite(c(fifteen, list(sex = SEX_FEMALE)))$ketamine), 2.69, 2, "2.69 in her")
  # adults of 70 kg and 170 cm, at the reference age
  expect_on_page(100 * (1 - childFFM(70, 170, 35, FALSE) / childFFM(70, 170, 35, TRUE)), 18, 0,
                 "the difference is 18%")
})

test_that("the obese five-year-old is the page's", {
  lean <- childFFM(20, 110, 5, TRUE)
  obese <- childFFM(30, 110, 5, TRUE)
  expect_on_page(30 / 1.1^2, 25, 0, "a body mass index of 25")
  expect_on_page(obese, 20.3, 1, "fat-free mass is 20.3 kg")
  expect_on_page(100 * (obese / lean - 1), 28, 0, "only 28% more")
  expect_match(childPage(), "His 1 mg/kg is now 30 mg, half again as much", fixed = TRUE)
  expect_on_page(max(childEffectSite(list(weight = 30))$ketamine), 2.52, 2, "peaks at 2.52 mcg/mL")
})

test_that("the pages that point at the scenario say what it shows", {
  # Propofol in a five-year-old gives ketamine to the same child with the
  # scaling on and off, and says by how much the curve falls.  (Its figures
  # predated ketamine's move to Ihmsen 2001, 2026-11-30, and said the peak
  # fell by a third.)
  propofol <- helpScenarioById("child-propofol")
  expect_equal(unlist(propofol$patient[c("age", "weight", "height")]),
               unlist(childScenario()$patient[c("age", "weight", "height")]))
  ketamine <- data.frame(Drug = "ketamine", Time = 0, Dose = 1, Units = "mg/kg", stringsAsFactors = FALSE)
  on <- childEffectSite(doses = ketamine)$ketamine
  off <- childEffectSite(adjustToFFM = FALSE, doses = ketamine)$ketamine
  adult <- childEffectSite(list(weight = 70, height = 170, age = 40), adjustToFFM = FALSE,
                           doses = ketamine)$ketamine
  page <- helpReadMarkdown("scenarios/child-propofol")
  expect_match(page, "The curves are identical", fixed = TRUE)
  expect_equal(off, adult, tolerance = 1e-9)
  expect_match(page, "run 19 to 28% lower over the two hours (the peak 20% lower)", fixed = TRUE)
  fall <- 100 * (1 - on / off)[childGrid >= 1]
  expect_true(abs(min(fall) - 19) < 0.51 && abs(max(fall) - 28) < 0.51,
              info = paste(range(fall), collapse = " to "))
  expect_true(abs(100 * (1 - max(on) / max(off)) - 20) < 0.51)
  # each of the three pages links the scenario, and its own page links back
  for (id in c("scenarios/child-propofol", "scenarios/obesity-fat-free-mass", "models/fat-free-mass"))
    expect_match(helpReadMarkdown(id), "child-fat-free-mass", fixed = TRUE, info = id)
  for (target in c("help:scenarios/obesity-fat-free-mass", "help:scenarios/child-propofol",
                   "help:models/fat-free-mass", "help:models/covariates"))
    expect_match(childPage(), target, fixed = TRUE, info = target)
})
