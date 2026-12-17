# Emtricitabine (R/drugs_emtricitabine.R): Valade 2014, Table 2, with the
# Emtriva label's Table 7 below a creatinine clearance of 140 mL/min.
# Drafted by Claude Code, 2026-11-29.  Expectations are computed here from
# the paper and the label, not from the drug file.

cg <- function(weight, age, female, scr) {
  (140 - age) * weight / (72 * scr) * (if (female) 0.85 else 1)
}
valade <- function(crcl) 22.3 * (crcl / 135)^0.33
labelLine <- function(crcl) 2.228 + 0.1453 * crcl

test_that("the label's line is the least-squares fit to its Table 7", {
  crcl <- c(107, 59.8, 40.9, 22.9)
  clf  <- c(302, 168, 138, 99) * 60 / 1000     # mL/min to L/h
  fit  <- stats::lm(clf ~ crcl)
  expect_equal(unname(round(coef(fit)[1], 3)), 2.228)
  expect_equal(unname(round(coef(fit)[2], 4)), 0.1453)
  # within 9% of every group
  expect_lt(max(abs(labelLine(crcl) / clf - 1)), 0.09)
  # Valade's term is 1.7 to 2.1 times the label below 60 mL/min
  expect_gt(min(valade(crcl[2:4]) / clf[2:4]), 1.65)
})

test_that("the two meet at 140 mL/min and the clearance is continuous there", {
  sw <- emtricitabineSwitch()
  expect_equal(round(sw, 1), 140.0)
  expect_equal(labelLine(sw), valade(sw), tolerance = 1e-6)
  expect_equal(emtricitabineClearance(sw - 1e-6), emtricitabineClearance(sw + 1e-6),
               tolerance = 1e-6)
  expect_equal(emtricitabineClearance(c(60, 100)), labelLine(c(60, 100)))
  expect_equal(emtricitabineClearance(c(160, 250)), valade(c(160, 250)))
  expect_gt(emtricitabineClearance(0), 0)
})

test_that("switch off: Table 2 and Cockcroft-Gault at total weight", {
  # a man with an assumed normal creatinine (0.9 mg/dL): CLcr 113 mL/min
  set <- emtricitabine(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(set$cl1 * 60, labelLine(cg(70, 35, FALSE, 0.9)))
  expect_equal(set$v1, 100)
  expect_equal(set$v2, 76.1)
  expect_equal(set$cl2 * 60, 5.89)
  expect_equal(set$ka_PO * 60, 0.616)
  expect_equal(set$bioavailability_PO, 1)
  # a creatinine of 0.5 mg/dL: CLcr 204 mL/min, Valade's term
  high <- emtricitabine(70, 170, 35, "male", adjustToFFM = FALSE, creatinine = 0.5)
  expect_equal(high$PK$default$cl1 * 60, valade(cg(70, 35, FALSE, 0.5)))
})

test_that("switch on: the volumes are anchored at Valade's cohort", {
  # the cohort's typical woman receives the published values
  set <- emtricitabine(69, 164.0, 35, "female")$PK$default
  expect_equal(set$v1, 100, tolerance = 1e-10)
  expect_equal(set$v2, 76.1, tolerance = 1e-10)
  expect_equal(set$cl2 * 60, 5.89, tolerance = 1e-10)
  # and Cockcroft-Gault reads the pharmacokinetic weight
  pkW <- pkSizeFactors(69, 164.0, 35, "female")$pkWeight
  expect_equal(set$cl1 * 60, labelLine(cg(pkW, 35, TRUE, 0.8)))
  # a man of 80 kg, 180 cm, 50 years is scaled by his fat-free mass against
  # the cohort's woman (Al-Sallami, computed here, not by the package)
  man <- emtricitabine(80, 180, 50, "male")$PK$default
  ffmMan <- (0.88 + 0.12 / (1 + (50 / 13.4)^(-12.7))) * 9270 * 80 /
    (6680 + 216 * 80 / 1.8^2)
  ffmRef <- (0.88 + 0.12 / (1 + (35 / 13.4)^(-12.7))) * 9270 * 70 /
    (6680 + 216 * 70 / 1.7^2)
  cohort <- cohortFactorsIndependent(list(weight = 69, height = 164.0, age = 35,
                                          men = 0, women = 179))
  vol <- ffmMan / ffmRef / cohort$volume
  expect_equal(man$v1, 100 * vol, tolerance = 1e-10)
  expect_equal(man$v2, 76.1 * vol, tolerance = 1e-10)
  expect_equal(man$cl2 * 60, 5.89 * vol^0.75, tolerance = 1e-10)
})

test_that("pregnancy multiplies the blank-creatinine clearance by 1.5", {
  pkW <- pkSizeFactors(70, 170, 35, "female")$pkWeight
  crcl <- cg(pkW, 35, TRUE, 0.8)
  not <- emtricitabine(70, 170, 35, "female")$PK$default$cl1 * 60
  yes <- emtricitabine(70, 170, 35, "female", pregnant = TRUE)$PK$default$cl1 * 60
  expect_equal(not, labelLine(crcl))
  expect_equal(yes, emtricitabineClearance(1.5 * crcl))
  expect_equal(round(yes / not, 2), 1.43)
})

test_that("one dose through the engine: two compartments, first-order absorption", {
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  w <- withOutputTimes(seq(0, 72 * 60, by = 1), simulateDrugsWithCovariates(
    data.frame(Drug = "emtricitabine", Time = 0, Dose = 200, Units = "mg PO",
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", 72 * 60, FALSE, adjustToFFM = FALSE,
    creatinine = 0.5))$emtricitabine$wide
  # An independent solution, by the matrix exponential, in mg/L
  cl <- valade(cg(70, 35, FALSE, 0.5)); q <- 5.89; v1 <- 100; v2 <- 76.1
  A <- matrix(c(-0.616, 0, 0,
                0.616, -(cl + q) / v1, q / v2,
                0, q / v1, -q / v2), 3, byrow = TRUE)
  h <- seq(0, 72, by = 0.25)
  ref <- vapply(h, function(t) {
    e <- eigen(A * t)
    x <- Re(e$vectors %*% diag(exp(e$values)) %*% solve(e$vectors)) %*% c(200, 0, 0)
    x[2] / v1
  }, numeric(1))
  got <- approx(w$Time / 60, w$Plasma, h)$y
  expect_lt(max(abs(got - ref)), 1e-6 * max(ref))
  # the area to infinity is dose / CL: the trapezoid to 72 h plus the tail
  slow <- min(abs(eigen(A[2:3, 2:3])$values))
  hh <- w$Time / 60
  auc <- sum(diff(hh) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) +
    tail(w$Plasma, 1) / slow
  expect_equal(auc, 200 / cl, tolerance = 1e-3)
})

test_that("the dose units are the label's", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "emtricitabine", ]
  expect_identical(row$Concentration.Units, "mcg")
  expect_true(all(c("mg PO", "mg PO qd", "mg/kg PO", "mg/kg PO qd") %in%
                    unlist(row$Units)))
})
