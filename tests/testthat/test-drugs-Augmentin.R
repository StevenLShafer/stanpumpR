# Augmentin (R/combination-products.R): dosed in mg of amoxicillin, drawn as
# amoxicillin (R/drugs_amoxicillin.R); clavulanate is not drawn.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

test_that("Augmentin is dosed in mg of amoxicillin and draws only amoxicillin", {
  expect_setequal(combinationComponents("Augmentin"), "amoxicillin")
  out <- expandCombinationProducts(data.frame(Drug = "Augmentin", Time = 0, Dose = 875,
                                              Units = "mg PO bid", stringsAsFactors = FALSE))
  expect_identical(out$Drug, "amoxicillin")
  expect_identical(out$Units, "mg PO bid")
  expect_equal(out$Dose, 875)
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "Augmentin", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid", "mg PO tid", "mg/kg PO",
                                      "mg/kg PO bid", "mg/kg PO tid"))
  expect_identical(row$Category, "Antibiotics")
  # amoxicillin stays a drug of its own
  expect_identical(lab$Category[lab$Drug == "amoxicillin"], "Antibiotics")
})

test_that("the same curve as amoxicillin entered alone", {
  run <- function(drug) simulateDrugsWithCovariates(
    data.frame(Drug = drug, Time = 0, Dose = 875, Units = "mg PO bid", stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", 2 * 1440, FALSE)$amoxicillin$wide
  expect_equal(run("Augmentin")$Plasma, run("amoxicillin")$Plasma)
})

test_that("a click on the amoxicillin panel finds the product the table holds", {
  expect_identical(combinationProductOf("amoxicillin", data.frame(Drug = "Augmentin")), "Augmentin")
  expect_identical(combinationProductOf("amoxicillin",
                                        data.frame(Drug = c("Augmentin", "amoxicillin"))),
                   "amoxicillin")
})

test_that("875/125 mg every 12 hours at steady state against the label", {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "Augmentin", Time = 0, Dose = 875, Units = "mg PO bid",
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", 4 * 1440, FALSE)$amoxicillin$wide
  s <- w$Time >= 3 * 1440 & w$Time <= 4 * 1440
  auc <- sum(diff(w$Time[s]) * (head(w$Plasma[s], -1) + tail(w$Plasma[s], -1)) / 2) / 60
  # the label's 53.5 mcg.h/mL in 14 healthy adults; the model 62.4, 17% higher
  expect_gt(auc / 53.5, 1.05)
  expect_lt(auc / 53.5, 1.30)
})
