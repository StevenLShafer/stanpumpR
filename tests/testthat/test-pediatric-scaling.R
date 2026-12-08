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
})
