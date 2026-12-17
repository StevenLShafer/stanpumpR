# Adult clearance scaled to a child under 5 (R/pediatricScaling.R; Steven L.
# Shafer, 2026-12-08, after Calvier 2017, papers/digests/PMID_27510367.md)

test_that("an adult model scaled to a child under 5 is flagged", {
  # acetaminophen: an adult model with no maturation term, scaled by
  # pkSizeFactors()
  child <- getDrugPK("acetaminophen", 12, 87, 2, "male")
  expect_true(isTRUE(child$adultScalingInChild))
  expect_null(getDrugPK("acetaminophen", 20, 115, 6, "male")$adultScalingInChild)
  expect_null(getDrugPK("acetaminophen", 70, 170, 40, "male")$adultScalingInChild)
})

test_that("the flag needs the fat-free-mass scaling to have been applied", {
  off <- getDrugPK("acetaminophen", 12, 87, 2, "male", adjustToFFM = FALSE)
  expect_null(off$adultScalingInChild)
})

test_that("a model with its own maturation, or fitted in children, is not flagged", {
  expect_null(getDrugPK("dexmedetomidine", 12, 87, 2, "male")$adultScalingInChild)
  expect_null(getDrugPK("tramadol", 12, 87, 2, "male")$adultScalingInChild)
  for (drug in PEDIATRIC_SCALING_OWN_MATURATION)
    expect_true(exists(drug, mode = "function"), info = drug)
})

test_that("a model group's chosen candidate is looked up", {
  expect_false(pediatricScalingFlag("carboplatin", "carboplatinPediatric", TRUE))
  expect_true(pediatricScalingFlag("carboplatin", "carboplatinDuffull", TRUE))
  expect_false(pediatricScalingFlag("acetaminophen", NULL, FALSE))
})

test_that("a cohort of children is not an adult anchor, and a cohort leaves no trace", {
  pediatricScalingTraceReset()
  kids <- cohortSizeFactors(weight = 15, age = 4, men = 5, women = 5, height = 100)
  expect_equal(kids$age, 4)
  expect_false(pediatricScalingTraceRecorded())
  pkSizeFactors(12, 87, 2, "male", TRUE, cohort = kids)
  expect_false(pediatricScalingTraceRecorded())
  adults <- cohortSizeFactors(weight = 75, age = 40, men = 5, women = 5, height = 172)
  pkSizeFactors(12, 87, 2, "male", TRUE, cohort = adults)
  expect_true(pediatricScalingTraceRecorded())
  pediatricScalingTraceReset()
})

test_that("the notice names the drugs and leaves out companions", {
  expect_null(pediatricScalingMessage(character(0)))
  entries <- list(acetaminophen = list(adultScalingInChild = TRUE),
                  propofol = list(),
                  "propofol (Schnider)" = list(adultScalingInChild = TRUE,
                                               companionOf = "propofol"))
  expect_identical(pediatricScalingDrugs(entries), "acetaminophen")
  msg <- pediatricScalingMessage("acetaminophen")
  expect_match(msg, "child under 5: acetaminophen\\.")
  expect_match(msg, "either direction")
  expect_no_match(msg, "0.75")
})

test_that("models whose source studied young children are not flagged (Devin on PR 1239)", {
  # moxifloxacin: Willmann 2019, 3 months to 18 years, reads only pkWeight
  expect_null(getDrugPK("moxifloxacin", 12, 87, 2, "male")$adultScalingInChild)
  # pregabalin: Chan 2021, children 4-16 years (CodeRabbit on PR 1239)
  expect_null(getDrugPK("pregabalin", 12, 87, 2, "male")$adultScalingInChild)
  # the carboplatin group chooses Peng 1995 (from 1 month) for an infant
  infant <- getDrugPK("carboplatin", 8, 70, 0.5, "male")
  expect_null(infant$adultScalingInChild)
  expect_true("carboplatinPeng" %in% pediatricScalingGroupCandidates())
  expect_false(pediatricScalingFlag("carboplatin", "carboplatinPeng", TRUE))
})

test_that("anakinra is named only when its adult intravenous model is dosed", {
  child <- getDrugPK("anakinra", 12, 87, 2, "male")
  expect_true(isTRUE(child$adultScalingInChild))
  expect_identical(child$adultScalingRoutes, ROUTE_IV)
  entries <- list(anakinra = child)
  sc <- data.frame(Drug = "anakinra", Time = "0", Dose = "2", Units = "mg/kg SC")
  iv <- data.frame(Drug = "anakinra", Time = "0", Dose = "2", Units = "mg/kg")
  expect_identical(pediatricScalingDrugs(entries, sc), character(0))
  expect_identical(pediatricScalingDrugs(entries, iv), "anakinra")
})
