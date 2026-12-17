# Ethinyl estradiol and drospirenone (R/drugs_ethinylEstradiol.R,
# R/drugs_drospirenone.R), the components of Yaz and Yasmin, Reif 2013.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Appendix 1 and 2 as published, with the switch off", {
  e <- getDrugPK("ethinylEstradiol", 62, 168, 24, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(c(e$v1, e$v2, e$v3), c(23.9, 23.9, 1330))
  expect_equal(c(e$cl1, e$cl2, e$cl3) * 60, c(25.3, 8.49, 52.9))
  expect_equal(e$ka_PO * 60, 0.295, tolerance = 1e-6)
  expect_equal(e$tlag_PO / 60, 0.353, tolerance = 1e-6)
  d <- getDrugPK("drospirenone", 62, 168, 24, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(c(d$v1, d$v2), c(51.6, 204))
  expect_equal(c(d$cl1, d$cl2) * 60, c(3.52, 17.5))
  expect_equal(d$ka_PO * 60, 2.18, tolerance = 1e-6)
  expect_equal(d$tlag_PO / 60, 0.372, tolerance = 1e-6)
})

test_that("Table 3: steady-state AUC(0-24) by weight and age is dose over CL/F", {
  auc <- function(drug, dose, weight, age)
    dose / (getDrugPK(drug, weight, 168, age, "female")$PK$default$cl1 * 60)
  # ethinyl estradiol 20 mcg = 20000 ng, AUC in pg.h/mL
  expect_equal(auc("ethinylEstradiol", 2e4, 62, 24), 789.8, tolerance = 0.002)
  expect_equal(auc("ethinylEstradiol", 2e4, 51, 24), 844.3, tolerance = 0.005)
  expect_equal(auc("ethinylEstradiol", 2e4, 79.8, 24), 715.0, tolerance = 0.005)
  expect_equal(auc("ethinylEstradiol", 2e4, 62, 19), 829.9, tolerance = 0.005)
  expect_equal(auc("ethinylEstradiol", 2e4, 62, 34), 736.7, tolerance = 0.005)
  # drospirenone 3 mg = 3000 mcg, AUC in ng.h/mL
  expect_equal(auc("drospirenone", 3000, 62, 24), 850.6, tolerance = 0.002)
  expect_equal(auc("drospirenone", 3000, 51, 24), 917.6, tolerance = 0.005)
  expect_equal(auc("drospirenone", 3000, 79.8, 24), 760.5, tolerance = 0.005)
})

test_that("the age term floors at 18 and every legal patient is finite", {
  a <- getDrugPK("ethinylEstradiol", 3, 50, 0, "female")$PK$default$cl1
  b <- getDrugPK("ethinylEstradiol", 3, 50, 18, "female")$PK$default$cl1
  expect_equal(a, b)
  expect_gt(a, 0)
  expect_gt(getDrugPK("drospirenone", 0.5, 40, 0, "male")$PK$default$cl1, 0)
})

test_that("body size: the cohort's woman gets the published volumes", {
  h <- 100 * sqrt(62 / 22)
  on <- getDrugPK("ethinylEstradiol", 62, h, 24, "female")$PK$default
  expect_equal(on$v3, 1330, tolerance = 1e-9)
  expect_equal(on$cl3 * 60, 52.9, tolerance = 1e-9)
  big <- getDrugPK("drospirenone", 100, h, 24, "female")$PK$default
  # the clearance carries its own weight term and nothing more
  expect_equal(big$cl1 * 60, 3.52 * (1 + 0.00672 * 38), tolerance = 1e-12)
  expect_gt(big$v1, 51.6)
})

test_that("Yaz: once daily for three weeks against an independent solution", {
  dt <- data.frame(Drug = "Yaz", Time = 0, Dose = 1, Units = "tablet PO qd")
  r <- simulateDrugsWithCovariates(dt, events, 62, 168, 24, "female", 21 * 1440, FALSE)
  expect_setequal(names(r), c("ethinylEstradiol", "drospirenone"))
  check <- function(drug, dose) {
    p <- getDrugPK(drug, 62, 168, 24, "female")$PK$default
    k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
    k13 <- p$cl3 / p$v1; k31 <- if (p$cl3 > 0) p$cl3 / p$v3 else 0
    A <- matrix(0, 4, 4)
    A[1, 1] <- -p$ka_PO
    A[2, ] <- c(p$ka_PO, -(k10 + k12 + k13), k21, k31)
    A[3, 2:3] <- c(k12, -k21)
    A[4, c(2, 4)] <- c(k13, -k31)
    w <- r[[drug]]$wide
    t <- w$Time[w$Time > 20 * 1440 + p$tlag_PO]
    # the state just after the lag of day 20's tablet (the 21st), every earlier dose
    # propagated exactly
    expm <- function(M) { e <- eigen(M); Re(e$vectors %*% diag(exp(e$values)) %*% solve(e$vectors)) }
    x <- c(0, 0, 0, 0)
    for (n in 0:19) x <- expm(A * 1440) %*% (x + c(dose, 0, 0, 0)) # to the next day's lag
    x <- x + c(dose, 0, 0, 0)
    ref <- vapply(t, function(s) (expm(A * (s - 20 * 1440 - p$tlag_PO)) %*% x)[2] / p$v1, 0)
    got <- w$Plasma[w$Time > 20 * 1440 + p$tlag_PO]
    expect_lt(max(abs(got - ref)) / max(ref), 1e-6)
  }
  check("ethinylEstradiol", 0.02 * 1e6)   # ng
  check("drospirenone", 3 * 1e3)          # mcg
})

test_that("Yasmin brings 1.5 times Yaz's ethinyl estradiol and the same drospirenone", {
  run <- function(product) simulateDrugsWithCovariates(
    data.frame(Drug = product, Time = 0, Dose = 1, Units = "tablet PO"),
    events, 62, 168, 24, "female", 2 * 1440, FALSE)
  a <- run("Yaz"); b <- run("Yasmin")
  expect_equal(max(b$ethinylEstradiol$wide$Plasma) / max(a$ethinylEstradiol$wide$Plasma),
               1.5, tolerance = 1e-9)
  expect_equal(b$drospirenone$wide$Plasma, a$drospirenone$wide$Plasma)
})

test_that("the labels: drospirenone agrees, ethinyl estradiol is the disagreement stated", {
  dt <- data.frame(Drug = "Yaz", Time = 0, Dose = 1, Units = "tablet PO qd")
  r <- simulateDrugsWithCovariates(dt, events, 62, 168, 24, "female", 21 * 1440, FALSE)
  day21 <- function(drug) {
    w <- r[[drug]]$wide; i <- w$Time >= 20 * 1440
    list(auc = sum(diff(w$Time[i]) * (head(w$Plasma[i], -1) + tail(w$Plasma[i], -1)) / 2) / 60,
         cmax = max(w$Plasma[i]))
  }
  d <- day21("drospirenone")
  # Yaz label Table 3, cycle 1 day 21: AUC 763 ng.h/mL, Cmax 70.3 ng/mL
  expect_lt(abs(d$auc / 763 - 1), 0.15)
  expect_lt(abs(d$cmax / 70.3 - 1), 0.10)
  e <- day21("ethinylEstradiol")
  # the model's 790 pg.h/mL against the label's 220 (the help page says so)
  expect_equal(e$auc, 790, tolerance = 0.01)
  expect_gt(e$auc / 220, 3.4)
})
