# Cefuroxime (R/drugs_cefuroximeAlqahtani.R, Alqahtani 2018;
# R/drugs_cefuroximeMouton.R, Mouton 2025; R/drugs_cefuroximeSchouwenburg.R,
# Schouwenburg 2026; the group in R/modelSelection.R).  Drafted by Claude Code,
# 2026-11-30.  The expectations are the sources' printed equations, computed
# here from the helpers' formulas, not read from the drug files.

events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

test_that("Alqahtani 2018, Table 2: switch off gives the published values", {
  for (sex in c("male", "female")) {
    set <- cefuroximeAlqahtani(80, 175, 60, sex, adjustToFFM = FALSE, creatinine = 1.1)$PK$default
    crcl <- (140 - 60) * 80 / (72 * 1.1) * if (sex == "female") 0.85 else 1
    expect_equal(set$cl1 * 60, 3.43 * (crcl / 78.5)^0.56)
    expect_equal(set$v1, 3.88)
    expect_equal(set$v2, 5.7)
    expect_equal(set$cl2 * 60, 22.2)
    expect_equal(set$cl3, 0)
  }
})

test_that("Alqahtani: the cohort's typical patient takes the published volumes; a floor on CLCR", {
  cohort <- do.call(cohortSizeFactors, CEFUROXIME_ALQAHTANI_COHORT)
  size <- pkSizeFactors(100, 180, 50, "male", TRUE, cohort = cohort)
  set <- cefuroximeAlqahtani(100, 180, 50, "male")$PK$default
  expect_equal(set$v1, 3.88 * size$volume)
  expect_equal(set$cl2 * 60, 22.2 * size$clearance)
  # renal failure: the clearance stays finite and positive at the 1 mL/min floor
  low <- cefuroximeAlqahtani(70, 170, 60, "male", creatinine = 1000)$PK$default
  expect_equal(low$cl1 * 60, 3.43 * (1 / 78.5)^0.56)
  expect_equal_rounded(c(v1 = 4.006076, cl1 = 0.0702510),
                       unlist(cefuroximeAlqahtani(70, 170, 35, "male")$PK$default[c("v1", "cl1")]))
})

test_that("Mouton 2025: MDRD times BSA/1.73 on CL, Janmahasatian FFM on the volumes", {
  for (adj in c(TRUE, FALSE)) {
    set <- cefuroximeMouton(85, 172, 69, "female", adjustToFFM = adj, creatinine = 1.0)$PK$default
    ffm <- 9270 * 85 / (8780 + 244 * 85 / 1.72^2) / 58.2
    egfr <- 175 * 1.0^-1.154 * 69^-0.203 * 0.742 *
      (0.007184 * 85^0.425 * 172^0.725) / 1.73
    expect_equal(set$cl1 * 60, 8.0 * egfr / 93, tolerance = 1e-6)
    expect_equal(set$v1, 6.3 * ffm, tolerance = 1e-6)
    expect_equal(set$v2, 14.3 * ffm, tolerance = 1e-6)
    expect_equal(set$cl2 * 60, 26.5 * ffm^0.75, tolerance = 1e-6)
  }
})

test_that("Schouwenburg 2026, Table 3: allometric weight, bedside Schwartz, postnatal age", {
  set <- cefuroximeSchouwenburg(9, 75, 1, "female", adjustToFFM = FALSE, creatinine = 0.3)$PK$default
  w <- 9 / 70
  crcl <- 0.413 * 75 / 0.3
  expect_equal(set$cl1 * 60, 5.29 * w^0.75 * (crcl / 81.3)^0.754 * (365.25 / 391)^0.0869)
  expect_equal(set$v1, 5.02 * w)
  expect_equal(set$v2, 12.3 * w)
  expect_equal(set$cl2 * 60, 27.9 * w^0.75)
  # at birth the postnatal age is held at 1 day, so the clearance is finite and positive
  newborn <- cefuroximeSchouwenburg(3.5, 50, 0, "male", adjustToFFM = FALSE, creatinine = 0.6)$PK$default
  expect_equal(newborn$cl1 * 60,
               5.29 * (3.5 / 70)^0.75 * (0.413 * 50 / 0.6 / 81.3)^0.754 * (1 / 391)^0.0869)
})

test_that("the group chooses by the source populations", {
  pick <- function(w, h, a) cefuroxime(w, h, a, "male")$modelChosen
  expect_equal(pick(70, 170, 35), "cefuroximeAlqahtani")
  expect_equal(pick(15, 100, 4), "cefuroximeSchouwenburg")
  expect_equal(pick(80, 170, 85), "cefuroximeMouton")   # older than Alqahtani's 80
  expect_equal(pick(115, 180, 60), "cefuroximeMouton")  # heavier than Alqahtani's 111.8
  expect_setequal(names(formals(cefuroxime)),
                  c("weight", "height", "age", "sex", "adjustToFFM", "creatinine", "pregnant"))
})

test_that("pregnancy raises the adults' renal function by half with the creatinine blank", {
  a0 <- cefuroximeAlqahtani(70, 165, 30, "female")$PK$default$cl1
  a1 <- cefuroximeAlqahtani(70, 165, 30, "female", pregnant = TRUE)$PK$default$cl1
  expect_equal(a1 / a0, 1.5^0.56)
  m0 <- cefuroximeMouton(70, 165, 30, "female")$PK$default$cl1
  m1 <- cefuroximeMouton(70, 165, 30, "female", pregnant = TRUE)$PK$default$cl1
  expect_equal(m1 / m0, 1.5)
  # a measured creatinine already carries it
  expect_equal(cefuroximeMouton(70, 165, 30, "female", creatinine = 0.6, pregnant = TRUE)$PK$default$cl1,
               cefuroximeMouton(70, 165, 30, "female", creatinine = 0.6)$PK$default$cl1)
})

test_that("1500 mg as a bolus: AUC is dose / CL, threshold 8 mg/L total, no band", {
  dt <- data.frame(Drug = "cefuroxime", Time = 0, Dose = 1500, Units = "mg")
  w <- simulateDrugsWithCovariates(dt, events, 70, 170, 35, "male", 2880, FALSE)$cefuroxime$wide
  set <- cefuroxime(70, 170, 35, "male")$PK$default
  auc <- sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2)
  expect_equal(auc, 1500 / set$cl1, tolerance = 0.01)
  x <- cefuroxime(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC), c(0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "cefuroxime", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 8)
})
