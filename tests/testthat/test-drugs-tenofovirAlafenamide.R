# Tenofovir alafenamide and the tenofovir it forms
# (R/drugs_tenofovirAlafenamide.R): Thoueille 2023, supplement Table S3.
# Drafted by Claude Code, 2026-11-30.  Expectations are computed here from the
# paper, not from the drug file.

cg <- function(weight, age, female, scr) {
  (140 - age) * weight / (72 * scr) * (if (female) 0.85 else 1)
}
tfvCl <- function(crcl, age, bh = FALSE) {
  42.2 * (1 + 0.707 * (crcl - 100) / 100) * (1 - 0.250 * (max(age, 18) - 51) / 51) *
    (if (bh) 1.122 else 1)
}
mw <- 287.21 / 476.47

test_that("switch off: Table S3 as printed", {
  taf <- tenofovirAlafenamide(70, 170, 35, "male", adjustToFFM = FALSE)
  set <- taf$PK$default
  expect_equal(set$v1, 49.8)
  expect_equal(set$cl1 * 60, 211)
  expect_equal(set$ka_PO * 60, 2)
  expect_equal(set$bioavailability_PO, 1)
  expect_identical(taf$metabolite$name, "tenofovir")
  expect_equal(taf$metabolite$kFormation, 211 / 49.8 / 60)
  expect_equal(taf$metabolite$mwRatio, mw)
  tfv <- tenofovir(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(tfv$v1, 2380)
  expect_equal(tfv$cl1 * 60, tfvCl(cg(70, 35, FALSE, 0.9), 35))
  # Thoueille's reference: CLcr 100 mL/min, 51 years -> 42.2 L/h
  expect_equal(tenofovirClearance(100, 51), 42.2)
})

test_that("the covariates on tenofovir's clearance", {
  base <- tenofovir(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default$cl1
  black <- tenofovir(70, 170, 35, "male", adjustToFFM = FALSE, race = "black")$PK$default$cl1
  hisp <- tenofovir(70, 170, 35, "male", adjustToFFM = FALSE, ethnicity = "hispanic")$PK$default$cl1
  asian <- tenofovir(70, 170, 35, "male", adjustToFFM = FALSE, race = "asianChinese")$PK$default$cl1
  expect_equal(black / base, 1.122)
  expect_equal(hisp / base, 1.122)
  expect_equal(asian, base)
  # the age term is held at 18 below
  kid <- tenofovir(20, 120, 8, "male", adjustToFFM = FALSE, creatinine = 0.9)$PK$default$cl1 * 60
  expect_equal(kid, tfvCl(cg(20, 8, FALSE, adultEquivalentCreatinine(0.9, 8, "male")), 18))
  # the linear renal term stays positive at no creatinine clearance
  expect_equal(tenofovirClearance(0, 51), 42.2 * (1 - 0.707))
  expect_gt(tenofovir(70, 170, 35, "male", creatinine = 15)$PK$default$cl1, 0)
})

test_that("switch on: TAF and tenofovir anchored at their own cohorts", {
  taf <- tenofovirAlafenamide(75, 172, 62, "male")$PK$default
  cohortTaf <- cohortFactorsIndependent(list(weight = 75, height = 172, age = 62,
                                             men = 45, women = 9))
  manTaf <- tenofovirAlafenamide(75, 172, 62, "male", adjustToFFM = FALSE)$PK$default
  ffm <- function(w, h, a) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w /
    (6680 + 216 * w / (h / 100)^2)
  vol <- ffm(75, 172, 62) / ffm(70, 170, 35) / cohortTaf$volume
  expect_equal(taf$v1, 49.8 * vol, tolerance = 1e-10)
  expect_equal(taf$cl1 * 60, 211 * vol^0.75, tolerance = 1e-10)
  expect_equal(manTaf$v1, 49.8)
  cohortTfv <- cohortFactorsIndependent(list(weight = 74, height = 173, age = 51,
                                             men = 339, women = 147))
  tfv <- tenofovir(80, 180, 50, "male")$PK$default
  expect_equal(tfv$v1, 2380 * ffm(80, 180, 50) / ffm(70, 170, 35) / cohortTfv$volume,
               tolerance = 1e-10)
  pkW <- pkSizeFactors(80, 180, 50, "male")$pkWeight
  expect_equal(tfv$cl1 * 60, tfvCl(cg(pkW, 50, FALSE, 0.9), 50), tolerance = 1e-10)
})

test_that("pregnancy: Yu 2026's third trimester", {
  off <- tenofovirAlafenamide(70, 170, 35, "female")$PK$default
  on  <- tenofovirAlafenamide(70, 170, 35, "female", pregnant = TRUE)$PK$default
  expect_equal(on$bioavailability_PO / off$bioavailability_PO, 0.949)
  expect_equal(on$cl1, off$cl1)
  t0 <- tenofovir(70, 170, 35, "female")$PK$default
  t1 <- tenofovir(70, 170, 35, "female", pregnant = TRUE)$PK$default
  expect_equal(t1$cl1 / t0$cl1, 1.131)
  expect_equal(t1$v1, t0$v1)
  # a measured pregnant creatinine already carries the change
  m0 <- tenofovir(70, 170, 35, "female", creatinine = 0.5)$PK$default
  m1 <- tenofovir(70, 170, 35, "female", creatinine = 0.5, pregnant = TRUE)$PK$default
  expect_equal(m1$cl1, m0$cl1)
  expect_match(tenofovirAlafenamide(70, 170, 35, "female", pregnant = TRUE)$reference,
               "Clin Pharmacokinet 2026")
})

test_that("one dose through the engine: TAF into tenofovir, molar", {
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- withOutputTimes(seq(0, 120 * 60, by = 5), simulateDrugsWithCovariates(
    data.frame(Drug = "tenofovirAlafenamide", Time = 0, Dose = 25, Units = "mg PO",
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", 120 * 60, FALSE, adjustToFFM = FALSE))
  w <- sim$tenofovirAlafenamide$wide
  m <- sim$tenofovir$wide
  # An independent solution by the matrix exponential, in mg, then ng/mL
  ka <- 2; k <- 211 / 49.8; cl <- tfvCl(cg(70, 35, FALSE, 0.9), 35); kt <- cl / 2380
  A <- matrix(c(-ka, 0, 0,
                ka, -k, 0,
                0, k * mw, -kt), 3, byrow = TRUE)
  h <- c(0.25, 0.5, 1, 2, 4, 8, 24, 48, 96)
  ref <- t(vapply(h, function(t) {
    e <- eigen(A * t)
    Re(e$vectors %*% diag(exp(e$values)) %*% solve(e$vectors)) %*% c(25, 0, 0)
  }, numeric(3)))
  gotTaf <- approx(w$Time / 60, w$Plasma, h)$y
  gotTfv <- approx(m$Time / 60, m$Plasma, h)$y
  expect_equal(gotTaf, ref[, 2] / 49.8 * 1000, tolerance = 1e-5)
  expect_equal(gotTfv, ref[, 3] / 2380 * 1000, tolerance = 1e-5)
})

test_that("the label's checks, as the header states them", {
  # tenofovir AUC over a dosing interval at steady state = F dose mw / CL
  cl <- tenofovirClearance(cg(70, 35, FALSE, 0.9), 35)
  expect_equal(round(25 * mw / cl, 2), 0.30)
  expect_equal(round(25 * mw / 42.2, 2), 0.36)
  expect_equal(round(25 / 211, 2), 0.12)
  expect_equal(round(log(2) * 2380 / 42.2), 39)
  # the label's 15-29 mL/min study is 6.1 times the normal; the term gives 2.5
  expect_equal(round(2.07 / 0.34, 1), 6.1)
  expect_equal(round(tenofovirClearance(115, 51) / tenofovirClearance(22, 51), 1), 2.5)
})

test_that("the dose units and the metabolite row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "tenofovirAlafenamide", ]
  expect_identical(row$Concentration.Units, "ng")
  expect_true(all(c("mg PO", "mg PO qd") %in% unlist(row$Units)))
  met <- lab[lab$Drug == "tenofovir", ]
  expect_identical(met$Concentration.Units, "ng")
  expect_true(is.na(met$Category) || met$Category == "")
})
