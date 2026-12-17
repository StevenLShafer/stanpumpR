# Rilpivirine (R/drugs_rilpivirine.R): Aouri 2017's apparent oral
# one-compartment model with zero-order absorption.  Drafted by Claude Code,
# 2026-11-30.
#
# The parameters are Table 2's, read on the page image of the PDF.  The
# expectations are written from the published values independently of the
# drug file, in the paper's units (L and L/h), and converted here.

# Aouri M et al., Antimicrob Agents Chemother 2017;61:e00899-16, Table 2
CL_F <- 11.7   # L/h
V_F  <- 401    # L
D1_H <- 4      # h
# Table 1, medians: the cohort the published values belong to
COHORT <- list(groups = list(list(weight = 74, height = 175, age = 46,
                                  men = 181, women = 68)))

events <- data.frame(Time = double(), Event = character())

test_that("the published apparent parameters are reproduced with the switch off", {
  PK <- getDrugPK("rilpivirine", 74, 175, 46, "male", adjustToFFM = FALSE)
  set <- PK$PK$default
  expect_equal_rounded(V_F, set$v1)
  expect_equal_rounded(CL_F, set$cl1 * 60)
  # One compartment
  expect_equal(set$cl2, 0)
  expect_equal(set$cl3, 0)
  # Plasma, ng/mL, no effect site, no MEAC, no band
  expect_identical(PK$Concentration.Units, "ng")
  expect_equal(PK$tPeak, 0)
  expect_equal(set$ke0, 0)
  expect_equal(PK$MEAC, 0)
  expect_equal(PK$typical, 0)
  # No covariate in the source: every patient gets the published values
  other <- getDrugPK("rilpivirine", 110, 160, 75, "female",
                     adjustToFFM = FALSE)$PK$default
  expect_equal_rounded(V_F, other$v1)
  expect_equal_rounded(CL_F, other$cl1 * 60)
})

test_that("absorption is zero order over 4 h with no lag, and no first-order depot", {
  PK <- getDrugPK("rilpivirine", 70, 170, 35, "male")
  expect_equal_rounded(D1_H * 60, PK$oralZeroOrder$duration)
  expect_equal(PK$oralZeroOrder$lag, 0)
  expect_equal(PK$PK$default$ka_PO, 0)
  expect_equal(PK$PK$default$bioavailability_PO, 0)
})

test_that("with the switch on the model is anchored at Aouri's cohort", {
  f <- cohortFactorsIndependent(COHORT)
  ref <- getDrugPK("rilpivirine", 70, 170, 35, "male")$PK$default
  expect_equal_rounded(V_F / f$volume, ref$v1)
  expect_equal_rounded(CL_F / f$clearance, ref$cl1 * 60)
  # A larger man is scaled up from the cohort by fat-free mass
  big <- getDrugPK("rilpivirine", 120, 180, 50, "male")$PK$default
  r <- ffmRatioMaleIndependent(120, 180, 50)
  expect_equal_rounded(V_F * r / f$volume, big$v1)
  expect_equal_rounded(CL_F * r^0.75 / f$clearance, big$cl1 * 60)
})

test_that("only oral units are offered for an apparent model", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "rilpivirine", ]
  units <- unlist(row$Units)
  expect_true(all(doseRoute(units) == ROUTE_PO))
  expect_identical(row$Default.Units, "mg PO qd")
  expect_identical(row$Category, "Other")
})

test_that("25 mg once daily at steady state matches the paper and the label", {
  wide <- simulateDrugsWithCovariates(
    data.frame(Drug = "rilpivirine", Time = 0, Dose = 25, Units = "mg PO qd"),
    events, 74, 175, 46, "male", 30 * 1440, FALSE,
    adjustToFFM = FALSE)$rilpivirine$wide
  day <- wide[wide$Time >= 29 * 1440, ]
  # Closed form for a zero-order input of 25 mg over 4 h every 24 h
  k <- CL_F / V_F
  ss <- 1 / (1 - exp(-k * 24))
  plateau <- (25 / D1_H) / CL_F * (1 - exp(-k * D1_H)) * 1000   # ng/mL
  peak   <- plateau * ss
  trough <- plateau * exp(-k * (24 - D1_H)) * ss
  expect_equal(max(day$Plasma), peak, tolerance = 1e-4)
  expect_equal(min(day$Plasma), trough, tolerance = 1e-4)
  # The peak at the end of the release, 4 h after the dose
  expect_equal_rounded(D1_H * 60, day$Time[which.max(day$Plasma)] - 29 * 1440)
  # 65.2 ng/mL against the authors' simulated mean trough of 69 (with
  # between-subject variability) and the label's phase 3 median of 73
  expect_equal_rounded(65.2, round(trough, 1))
  expect_equal_rounded(116.9, round(peak, 1))
  # AUC over the interval = dose / (CL/F): 2,137 ng.h/mL against the
  # label's phase 3 median 2,096
  auc <- sum(diff(day$Time) * (head(day$Plasma, -1) + tail(day$Plasma, -1)) / 2) / 60
  expect_equal(25 / CL_F * 1000, auc, tolerance = 0.005)
})

test_that("the half-life is the source's 24 h, half the label's", {
  set <- getDrugPK("rilpivirine", 74, 175, 46, "male",
                   adjustToFFM = FALSE)$PK$default
  expect_equal_rounded(23.8, round(log(2) / set$lambda_1 / 60, 1))
})
