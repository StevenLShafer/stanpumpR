# basiliximab: see R/basiliximab.R (the Simulect label's means), the group in
# R/modelSelection.R and its three candidates.
noEvents <- data.frame(Time = numeric(0), Event = character(0))

twoExponents <- function(pk) {
  k10 <- pk$cl1 / pk$v1; k12 <- pk$cl2 / pk$v1; k21 <- pk$cl2 / pk$v2
  s <- k10 + k12 + k21
  c((s + sqrt(s^2 - 4 * k10 * k21)) / 2, (s - sqrt(s^2 - 4 * k10 * k21)) / 2)
}

label <- list(
  basiliximabAdults      = c(vss = 8.6, halfLife = 7.2, cl = 41),
  basiliximabChildren    = c(vss = 4.8, halfLife = 9.5, cl = 17),
  basiliximabAdolescents = c(vss = 7.8, halfLife = 9.1, cl = 31)
)

test_that("switch off: each candidate is its group's label means, closed exactly", {
  for (m in names(label)) {
    pk <- get(m)(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
    L <- label[[m]]
    expect_equal(pk$v1 + pk$v2, L[["vss"]], info = m)
    expect_equal(pk$cl1 * 60 * 1000, L[["cl"]], info = m)
    expect_equal(log(2) / min(twoExponents(pk)) / 1440, L[["halfLife"]], tolerance = 1e-10, info = m)
    # V1 is the adults' share of Vss, 20 mg over the 7.1 mg/L peak
    expect_equal(pk$v1 / L[["vss"]], (20 / 7.1) / 8.6, info = m)
    # no size scaling with the switch off
    expect_equal(get(m)(30, 130, 10, "female", FALSE)$PK$default, pk, info = m)
  }
  pk <- basiliximabAdults(70, 170, 35, "male", FALSE)$PK$default
  expect_equal(round(c(pk$v1, pk$v2, pk$cl2 * 60 * 1000), 2), c(2.82, 5.78, 105.95))
})

test_that("switch on: each group's typical patient takes the label's values", {
  pk <- basiliximabAdults(70, 170, 35, "male")$PK$default
  expect_equal(pk$cl1 * 60 * 1000, 41, tolerance = 1e-6)
  for (m in c("basiliximabChildren", "basiliximabAdolescents")) {
    g <- if (m == "basiliximabChildren") "children" else "adolescents"
    cohort <- do.call(cohortSizeFactors, BASILIXIMAB_GROUPS[[g]]$cohort)
    anchor <- cohortFactorsIndependent(BASILIXIMAB_GROUPS[[g]]$cohort)
    expect_equal(cohort$volume, anchor$volume, tolerance = 1e-10)
    for (sex in c("male", "female")) {
      size <- pkSizeFactors(40, 150, 13, sex, TRUE, cohort = cohort)
      pk <- get(m)(40, 150, 13, sex)$PK$default
      expect_equal(pk$v1 + pk$v2, label[[m]][["vss"]] * size$volume)
      expect_equal(pk$cl1 * 60 * 1000, label[[m]][["cl"]] * size$clearance)
    }
  }
  # the group's 6-year-old boy is within a few percent of the published values
  pk <- basiliximabChildren(23.8, 120.1, 6, "male")$PK$default
  expect_equal(pk$cl1 * 60 * 1000, 17, tolerance = 0.05)
})

test_that("the group chooses by age", {
  pick <- function(age, wt) selectModel("basiliximab", age, wt)$model
  expect_equal(pick(0.5, 7), "basiliximabChildren")
  expect_equal(pick(6, 22), "basiliximabChildren")
  expect_equal(pick(14, 55), "basiliximabAdolescents")
  expect_equal(pick(18, 70), "basiliximabAdolescents")
  expect_equal(pick(19, 70), "basiliximabAdults")
  expect_equal(pick(80, 70), "basiliximabAdults")
  expect_equal(basiliximab(70, 170, 35, "male")$modelChosen, "basiliximabAdults")
  expect_equal(basiliximab(22, 120, 6, "male")$modelChosen, "basiliximabChildren")
})

test_that("two 20 mg doses saturate CD25 for about the label's 36 days", {
  dt <- data.frame(Drug = "basiliximab", Time = c(0, 30, 5760, 5790),
                   Dose = c(40, 0, 40, 0), Units = "mg/hr")
  o <- simulateDrugsWithCovariates(dt, noEvents, 70, 170, 35, "male", 80 * 1440, TRUE,
                                   adjustToFFM = FALSE)
  w <- o$basiliximab$wide
  # the peak after the first 20 mg over 30 minutes is about the label's 7.1 mg/L
  first <- max(w$Plasma[w$Time <= 60])
  expect_gt(first, 6.8)
  expect_lt(first, 7.1)
  days <- w$Time[max(which(w$Plasma > 0.2))] / 1440
  expect_gt(days, 36 - 14)
  expect_lt(days, 36 + 14)
  expect_equal(round(days), 31)
})

test_that("the library rows: a group with a Category, candidates without, threshold 0.2", {
  dd <- getDrugDefaultsGlobal()
  g <- dd[dd$Drug == "basiliximab", ]
  expect_equal(g$Category, "Other")
  expect_equal(g$endCe, 0.2)
  expect_equal(g$Concentration.Units, "mcg")
  for (m in names(label)) {
    r <- dd[dd$Drug == m, ]
    expect_true(is.na(r$Category) || r$Category == "")
    expect_equal(r$endCe, 0)  # the group carries the threshold, as teicoplanin's does
  }
  expect_true("basiliximab" %in% LONG_TERM_DRUGS)
})

test_that("the adults' label prints no patient count, and the reference says none (Devin's QA of #1069)", {
  ref <- basiliximab(70, 170, 35, "male")$reference
  expect_false(grepl("NA patients", ref, fixed = TRUE))
  expect_match(ref, "its patients (20-69 years)", fixed = TRUE)
  expect_match(basiliximab(22, 115, 6, "male")$reference, "its 25 patients", fixed = TRUE)
})
