# Dexmethylphenidate (R/drugs_dexmethylphenidate.R): methylphenidate's d-MPH
# model with the whole dose entering.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("the disposition and absorption are methylphenidate's; the whole dose enters", {
  for (sex in c("male", "female")) for (sw in c(TRUE, FALSE)) {
    d <- getDrugPK("dexmethylphenidate", 80, 175, 30, sex, adjustToFFM = sw)$PK$default
    m <- getDrugPK("methylphenidate",    80, 175, 30, sex, adjustToFFM = sw)$PK$default
    for (f in c("v1", "v2", "cl1", "cl2", "ka_PO", "tlag_PO")) expect_equal(d[[f]], m[[f]])
    expect_equal(d$bioavailability_PO, 1)
    expect_equal(m$bioavailability_PO, 0.5)
  }
})

test_that("the label's equivalence: 10 mg Focalin draws 20 mg racemic", {
  run <- function(drug, dose)
    simulateDrugsWithCovariates(data.frame(Drug = drug, Time = 0, Dose = dose, Units = "mg PO"),
                                events, 70, 170, 35, "male", 12 * 60, FALSE)[[drug]]$wide
  d <- run("dexmethylphenidate", 10)
  m <- run("methylphenidate", 20)
  expect_equal(d$Plasma, m$Plasma, tolerance = 1e-10)
  # the label: peak at 1 to 1.5 hours fasting, half-life about 2.2 hours
  tmax <- d$Time[which.max(d$Plasma)] / 60
  expect_gt(tmax, 0.8); expect_lt(tmax, 2.2)
})

test_that("no Concerta release, units, category, no band", {
  X <- getDrugPK("dexmethylphenidate", 70, 170, 35, "male")
  expect_null(X$oralPulses)
  d <- getDrugDefaults("dexmethylphenidate")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO bid"))
  expect_equal(d$Category, "Stimulants")
  PK <- dexmethylphenidate(70, 170, 35, "male")
  expect_equal(c(PK$lowerTypical, PK$typical, PK$upperTypical), c(0, 0, 0))
  expect_equal(PK$tPeak, 0)
})
