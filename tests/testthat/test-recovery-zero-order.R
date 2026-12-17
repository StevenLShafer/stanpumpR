# The time until threshold while a zero-order release is under way
# (releaseWindowsUnreported(), R/recoveryStates.R).  A dose released at a
# constant rate reaches the engines as rate rows, which the recovery states
# treat as delivery stopping would cancel; the drug is already given, so the
# time until threshold is not reported until the release ends.  Devin's
# review of PR #1145; Steven L. Shafer, 2026-12-01, "Separate PR".
events <- data.frame(Time = numeric(0), Event = character(0))

recoveryRun <- function(drug, dose, maximum, threshold)
{
  PK <- getDrugPK(drug, 70, 170, 35, "male")
  PK$endCe <- threshold
  simCpCe(dose, events, PK, maximum, TRUE)$wide
}

test_that("adalimumab: NA while the injection releases, exact once it has", {
  D1 <- ADALIMUMAB_D1 * 60
  r <- recoveryRun("adalimumab",
                   data.frame(Drug = "adalimumab", Time = 0, Dose = 40, Units = "mg SC"),
                   28 * 1440, 2)
  inside <- r$Time >= 0 & r$Time < D1
  expect_true(all(is.na(r$Recovery[inside])))
  expect_true(all(is.finite(r$Recovery[r$Time >= D1 & r$Time < 1440])))

  # Once the release has ended, every amount is in the depot or the
  # disposition: the crossing from an independent matrix-exponential solution
  p <- getDrugPK("adalimumab", 70, 170, 35, "male")$PK$default
  A <- rbind(c(-p$ka_RA, 0, 0),
             c(p$ka_RA, -(p$cl1 + p$cl2) / p$v1, p$cl2 / p$v2),
             c(0, p$cl2 / p$v1, -p$cl2 / p$v2))
  e <- eigen(A)
  expA <- function(t) Re(e$vectors %*% diag(exp(e$values * t)) %*% solve(e$vectors))
  x1 <- solve(A, (expA(D1) - diag(3)) %*% c(40 / D1, 0, 0))
  for (t in r$Time[r$Time >= D1 & r$Time <= 2 * 1440][c(1, 10, 40)]) {
    xt <- expA(t - D1) %*% x1
    cp <- function(s) (expA(s) %*% xt)[2] / p$v1
    # the last crossing: from the peak of the projected curve onward
    peak <- optimize(cp, c(0, 60 * 1440), maximum = TRUE)$maximum
    expect_gt(cp(peak), 2)
    s <- uniroot(function(s) cp(s) - 2, c(peak, 400 * 1440), tol = 1e-8)$root
    expect_equal(r$Recovery[r$Time == t], s, tolerance = 1e-3)
  }
})

test_that("a repeat injection blanks only its own release", {
  D1 <- ADALIMUMAB_D1 * 60
  wk2 <- 14 * 1440
  r <- recoveryRun("adalimumab",
                   data.frame(Drug = "adalimumab", Time = c(0, wk2), Dose = 40,
                              Units = "mg SC"),
                   28 * 1440, 2)
  expect_true(all(is.na(r$Recovery[r$Time >= wk2 & r$Time < wk2 + D1])))
  expect_true(all(is.finite(r$Recovery[r$Time >= D1 & r$Time < wk2])))
  expect_true(all(is.finite(r$Recovery[r$Time >= wk2 + D1 & r$Time < wk2 + 1440])))
})

test_that("an oral zero-order release (carvedilol) is blanked from the dose to its end", {
  z <- getDrugPK("carvedilol", 70, 170, 35, "male")$oralZeroOrder
  r <- recoveryRun("carvedilol",
                   data.frame(Drug = "carvedilol", Time = 0, Dose = 25, Units = "mg PO"),
                   1440, 5)
  end <- z$lag + z$duration
  expect_true(all(is.na(r$Recovery[r$Time >= 0 & r$Time < end])))
  expect_true(any(is.finite(r$Recovery[r$Time >= end])))
})

test_that("a share released into the circulation (insulin lispro) is blanked; a pump is not", {
  X <- getDrugPK("insulinLispro", 70, 170, 35, "male")
  expect_equal(X$zeroOrderSC$into, "central")
  lag <- if (is.null(X$zeroOrderSC$lag)) 0 else X$zeroOrderSC$lag
  end <- lag + X$zeroOrderSC$duration
  r <- recoveryRun("insulinLispro",
                   data.frame(Drug = "insulinLispro", Time = 0, Dose = 10, Units = "U SC"),
                   1440, 5)
  expect_true(all(is.na(r$Recovery[r$Time >= 0 & r$Time < end])))
  # A pump is delivery the user can stop: its portions do not blank the run
  p <- recoveryRun("insulinLispro",
                   data.frame(Drug = "insulinLispro", Time = 0, Dose = 1, Units = "U/hr SC"),
                   1440, 5)
  expect_true(any(is.finite(p$Recovery)))
})

test_that("releaseWindowsUnreported() is half open and leaves other times alone", {
  rec <- 1:6
  out <- releaseWindowsUnreported(rec, c(0, 1, 2, 3, 4, 5), data.frame(from = 1, to = 3))
  expect_equal(out, c(1, NA, NA, 4, 5, 6))
  expect_identical(releaseWindowsUnreported(rec, 0:5, NULL), rec)
})

test_that("a release that starts after the end of the run still blanks from its dose", {
  # CodeRabbit on #1158: with every box past the end, the windows were lost
  dose <- data.frame(Time = 0, Dose = 1, Units = "U SC", Bolus = FALSE, PO = FALSE,
                     IM = FALSE, IN = FALSE, SL = FALSE, RA = TRUE, RAslow = FALSE,
                     RArate = FALSE, PO2 = FALSE)
  block <- list(fraction = 0.3, duration = 60, into = "central", share = 0.3, lag = 900)
  out <- expandZeroOrderSC(dose, block, 600)
  expect_equal(nrow(out), 1)
  expect_equal(attr(out, "releaseWindows"), data.frame(from = 0, to = 960))
})
