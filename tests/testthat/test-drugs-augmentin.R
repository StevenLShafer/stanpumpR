# Augmentin (R/combination-products.R): dosed in mg of amoxicillin, drawn as
# the library's amoxicillin; clavulanate is not drawn.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Augmentin is dosed in mg of amoxicillin and draws only amoxicillin", {
  expect_setequal(combinationComponents("Augmentin"), "amoxicillin")
  out <- expandCombinationProducts(data.frame(Drug = "Augmentin", Time = 0, Dose = 875,
                                              Units = "mg PO bid"))
  expect_equal(as.character(out$Drug), "amoxicillin")
  expect_equal(out$Dose, 875)
  expect_equal(as.character(out$Units), "mg PO bid")
  expect_true(all(combinationUnitOk("Augmentin", c("mg PO", "mg PO bid", "mg PO tid",
                                                   "mg/kg PO bid"))))
  expect_false(any(combinationUnitOk("Augmentin", c("mg", "mg/hr", "mg PO XR"))))
  d <- getDrugDefaults("Augmentin")
  expect_equal(d$Category, "Antibiotics")
})

test_that("the amoxicillin curve against the Augmentin label's Table 3", {
  steady <- function(dose, units) {
    r <- simulateDrugsWithCovariates(
      data.frame(Drug = "Augmentin", Time = 0, Dose = dose, Units = units),
      events, 70, 170, 35, "male", 4 * 1440, FALSE)$amoxicillin$wide
    d <- r[r$Time >= 2 * 1440 & r$Time <= 3 * 1440, ]
    c(cmax = max(d$Plasma),
      auc = sum(diff(d$Time) * (head(d$Plasma, -1) + tail(d$Plasma, -1)) / 2) / 60)
  }
  # label: Cmax 3.3, 7.2, 11.6 mcg/mL; AUC0-24 26.7, 53.4, 53.5 mcg.h/mL
  a <- steady(250, "mg PO tid"); b <- steady(500, "mg PO tid"); c <- steady(875, "mg PO bid")
  expect_equal(unname(a["auc"]), 26.7, tolerance = 0.03)
  expect_equal(unname(b["auc"]), 53.4, tolerance = 0.03)
  expect_equal(unname(c["auc"]), 53.5, tolerance = 0.20)
  expect_equal(unname(a["cmax"]), 3.3, tolerance = 0.10)
  expect_equal(unname(b["cmax"]), 7.2, tolerance = 0.15)
  expect_equal(unname(c["cmax"]), 11.6, tolerance = 0.10)
  # and the same curve as amoxicillin entered alone
  r1 <- simulateDrugsWithCovariates(data.frame(Drug = "Augmentin", Time = 0, Dose = 500,
                                               Units = "mg PO"), events, 70, 170, 35, "male",
                                    1440, FALSE)$amoxicillin$wide
  r2 <- simulateDrugsWithCovariates(data.frame(Drug = "amoxicillin", Time = 0, Dose = 500,
                                               Units = "mg PO"), events, 70, 170, 35, "male",
                                    1440, FALSE)$amoxicillin$wide
  expect_equal(r1$Plasma, r2$Plasma)
})
