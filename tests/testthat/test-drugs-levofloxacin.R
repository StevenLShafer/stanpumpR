# Levofloxacin (R/drugs_levofloxacinPreston.R, Preston 1998;
# R/drugs_levofloxacinTao.R, Tao 2026; the group in R/modelSelection.R).
# Drafted by Claude Code, 2026-11-30.  The expectations are the sources'
# printed equations, computed here, not read from the drug files.

events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

test_that("Preston 1998: the race mix is the model-generation group's", {
  expect_equal(levofloxacinPrestonRaceMix(),
               (114 * -1.486 + 40 * -0.484 + 17 * -3.167 + 1 * 5.137) / 172)
  # the effects-coded race terms sum to zero, which confirms the minus signs
  expect_equal(sum(LEVOFLOXACIN_PRESTON$race), 0, tolerance = 1e-9)
})

test_that("Preston 1998, Tables 1 and 3: switch off gives the published model", {
  mix <- (114 * -1.486 + 40 * -0.484 + 17 * -3.167 + 1 * 5.137) / 172
  for (sex in c("male", "female")) {
    set <- levofloxacinPreston(80, 175, 60, sex, adjustToFFM = FALSE, creatinine = 1.1)$PK$default
    crcl <- (140 - 60) * 80 / (72 * 1.1) * if (sex == "female") 0.85 else 1
    expect_equal(set$cl1 * 60, 5.945 + mix + 0.070 * crcl - 0.032 * 60)
    expect_equal(set$v1, 0.836 * 80)
    expect_equal(set$cl2 * 60, 0.487 * 0.836 * 80)
    expect_equal(set$v2, 0.836 * 80 * 0.487 / 0.647)
    expect_equal(set$cl3, 0)
  }
})

test_that("Preston: the study's mean patient and Roberts 2016's patients", {
  # the model-generation group's means: 8.82 L/h against Table 1's mean 9.27
  mix <- levofloxacinPrestonRaceMix()
  expect_equal(round(5.945 + mix + 0.070 * 82.9 - 0.032 * 48.4, 2), 8.82)
  # Roberts 2016: median 7.49 L/h at a Cockcroft-Gault 70 mL/min, ages 61-70
  expect_equal(round(5.945 + mix + 0.070 * 70 - 0.032 * 65, 1), 7.4)
  # the reference man, 11.4 L/h = 190 mL/min, inside the label's 144-226 mL/min
  cl <- levofloxacinPreston(70, 170, 35, "male")$PK$default$cl1 * 1000
  expect_gt(cl, 144)
  expect_lt(cl, 226)
  expect_equal_rounded(c(v1 = 58.52, cl1 = 0.1897366),
                       unlist(levofloxacinPreston(70, 170, 35, "male")$PK$default[c("v1", "cl1")]))
  # clearance stays positive at 90 with no renal function
  expect_gt(levofloxacinPreston(40, 150, 90, "female", creatinine = 15)$PK$default$cl1, 0)
})

test_that("Tao 2026, Table 2: switch off gives the published model", {
  set <- levofloxacinTao(30, 135, 9, "female", adjustToFFM = FALSE, creatinine = 0.4)$PK$default
  w <- 30 / 24.05
  expect_equal(set$cl1 * 60, 6.85 * w^1.11 * (0.4 * 88.4 / 31.77)^-0.20)
  expect_equal(set$v1, 25.04 * w^1.83)
  expect_equal(set$cl2 * 60, 1.20)
  expect_equal(set$v2, 5.28)
})

test_that("Tao: Q and V2 are anchored at the cohort's typical child", {
  cohort <- do.call(cohortSizeFactors, LEVOFLOXACIN_TAO_COHORT)
  size <- pkSizeFactors(30, 135, 9, "male", TRUE, cohort = cohort)
  set <- levofloxacinTao(30, 135, 9, "male")$PK$default
  expect_equal(set$v2, 5.28 * size$volume)
  expect_equal(set$cl2 * 60, 1.20 * size$clearance)
  # the independent reconstruction of the anchor agrees
  ind <- cohortFactorsIndependent(LEVOFLOXACIN_TAO_COHORT)
  expect_equal(cohort$volume, ind$volume, tolerance = 1e-6)
  # a newborn stays finite and positive
  nb <- levofloxacinTao(3.5, 50, 0, "male")$PK$default
  expect_true(all(is.finite(unlist(nb))) && nb$cl1 > 0 && nb$v1 > 0)
})

test_that("the group chooses by the source populations", {
  pick <- function(w, h, a) levofloxacin(w, h, a, "male")$modelChosen
  expect_equal(pick(70, 170, 35), "levofloxacinPreston")
  expect_equal(pick(20, 115, 6), "levofloxacinTao")
  expect_equal(pick(55, 165, 17), "levofloxacinPreston")   # one year from each: the larger study
  expect_equal(pick(5, 60, 0.05), "levofloxacinTao")       # below 0.16 years: the nearer
  expect_setequal(names(formals(levofloxacin)),
                  c("weight", "height", "age", "sex", "adjustToFFM", "creatinine", "pregnant"))
})

test_that("pregnancy raises the adult renal function by half with the creatinine blank", {
  a0 <- levofloxacinPreston(70, 165, 30, "female")
  a1 <- levofloxacinPreston(70, 165, 30, "female", pregnant = TRUE)
  crcl <- creatinineClearanceCG(pkSizeFactors(70, 165, 30, "female", TRUE)$pkWeight, 30, "female",
                                adultEquivalentCreatinine(NULL, 30, "female"))
  expect_equal((a1$PK$default$cl1 - a0$PK$default$cl1) * 60, 0.070 * 0.5 * crcl)
  expect_equal(levofloxacinPreston(70, 165, 30, "female", creatinine = 0.6, pregnant = TRUE)$PK$default$cl1,
               levofloxacinPreston(70, 165, 30, "female", creatinine = 0.6)$PK$default$cl1)
})

test_that("500 mg over an hour: AUC is dose / CL; threshold 2.9 mg/L total, no band", {
  dt <- data.frame(Drug = "levofloxacin", Time = c(0, 60), Dose = c(500, 0), Units = "mg/hr")
  w <- simulateDrugsWithCovariates(dt, events, 70, 170, 35, "male", 4320, FALSE)$levofloxacin$wide
  set <- levofloxacin(70, 170, 35, "male")$PK$default
  auc <- sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2)
  expect_equal(auc, 500 / set$cl1, tolerance = 0.01)
  x <- levofloxacin(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC), c(0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "levofloxacin", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 2.9)
})

test_that("Tao's reference names the fat-free-mass scaling only when it is applied (Devin's QA of #1087)", {
  on  <- levofloxacinTao(24, 125, 7, "male")$reference
  off <- levofloxacinTao(24, 125, 7, "male", adjustToFFM = FALSE)$reference
  expect_match(on, "scaled by fat-free mass", fixed = TRUE)
  expect_false(grepl("fat-free mass", off, fixed = TRUE))
})
