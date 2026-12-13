# Devin's audit for Charles Minto (2026-12-09, of c4f33b5): the IV, oral and
# drug-library findings.  Each test failed on 627d942b.

noEvents <- function() data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
peak <- function(dose, drug) {
  d <- simulateDrugsWithCovariates(dose, noEvents(), 70, 170, 35, "male", 600, FALSE)
  max(d[[drug]]$wide$Plasma)
}

test_that("co-timed doses take the bioavailability of their sum", {
  one <- peak(data.frame(Drug = "gabapentin", Time = 0, Dose = 1200, Units = "mg PO"), "gabapentin")
  two <- peak(data.frame(Drug = "gabapentin", Time = 0, Dose = c(600, 600), Units = "mg PO"), "gabapentin")
  expect_equal(two, one, tolerance = 1e-9)
  one <- peak(data.frame(Drug = "buprenorphine", Time = 0, Dose = 16, Units = "mg SL"), "buprenorphine")
  two <- peak(data.frame(Drug = "buprenorphine", Time = 0, Dose = c(8, 8), Units = "mg SL"), "buprenorphine")
  expect_equal(two, one, tolerance = 1e-9)
})

test_that("the TCI controller searches to the effect-site peak of a drug given only ke0", {
  PK <- getDrugPK("acetaminophen", 70, 170, 50, "male", getDrugDefaults("acetaminophen"))
  K <- tciKinetics(PK)
  k <- PK$PK[[1]]
  expected <- effectSitePeakTime(c(k$p_coef_bolus_l1, k$p_coef_bolus_l2, k$p_coef_bolus_l3),
                                 K$lambda3, K$ke0)
  expect_gt(expected, 10)
  expect_equal(K$tPeak, expected)
})
