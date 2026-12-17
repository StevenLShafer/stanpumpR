# Spironolactone and canrenone (R/drugs_spironolactone.R), Tatipalli 2021.
events <- data.frame(Time = numeric(0), Event = character(0))
cohort <- list(64.1, 167.2, 30.3, "male")

test_that("Table 3 at the cohort's patient", {
  p <- do.call(getDrugPK, c(list("spironolactone"), cohort))$PK$default
  expect_equal(p$v1, 517, tolerance = 1e-9)
  expect_equal(p$v2, 777, tolerance = 1e-9)
  expect_equal(p$cl1 * 60, 629 * 0.3 + 217 * 0.7, tolerance = 1e-9)   # 340.6
  expect_equal(p$cl2 * 60, 89.9, tolerance = 1e-9)
  expect_equal(p$ka_PO, 5.22 / 60, tolerance = 1e-6)
  expect_equal(p$tlag_PO, 0.156 * 60)
  expect_equal(p$bioavailability_PO, 1)
  m <- do.call(getDrugPK, c(list("canrenone"), cohort))$PK$default
  expect_equal(c(m$v1, m$v2, m$cl1 * 60, m$cl2 * 60), c(189, 448, 17, 60),
               tolerance = 1e-9)
  # the switch off gives the published values for everyone
  off <- getDrugPK("spironolactone", 100, 190, 60, SEX_FEMALE, adjustToFFM = FALSE)$PK$default
  expect_equal(c(off$v1, off$cl1 * 60), c(517, 340.6), tolerance = 1e-9)
})

test_that("canrenone is formed from CLM1 x Fm, in mass (Shafer, 2026-12-01)", {
  PK <- do.call(spironolactone, cohort)
  expect_identical(PK$metabolite$name, "canrenone")
  expect_equal(PK$metabolite$kFormation * 60 * 517, 217 * 0.7, tolerance = 1e-9)
  expect_equal(PK$metabolite$mwRatio, 1)
  expect_equal(PK$metabolite$firstPassFraction, 0)
  expect_identical(METABOLITE_FORMATION_BASIS$basis[
    METABOLITE_FORMATION_BASIS$parent == "spironolactone"], "joint")
})

# Figure 1 written out independently: depot -> SPIR (2 cpt) -> CAN (2 cpt)
odeRef <- function(dose, times, h = 0.002) {
  ka <- 5.22; lag <- 0.156
  k20 <- (629 * 0.3 + 217 * 0.7) / 517; k23 <- 89.9 / 517; k32 <- 89.9 / 777
  kf <- 217 * 0.7 / 517
  k40 <- 17 / 189; k45 <- 60 / 189; k54 <- 60 / 448
  f <- function(A) c(-ka * A[1],
                     ka * A[1] - (k20 + k23) * A[2] + k32 * A[3],
                     k23 * A[2] - k32 * A[3],
                     kf * A[2] - (k40 + k45) * A[4] + k54 * A[5],
                     k45 * A[4] - k54 * A[5])
  A <- c(dose, 0, 0, 0, 0); t <- lag
  sp <- cn <- numeric(length(times))
  rk4 <- function(A, dt) {
    k1 <- f(A); k2 <- f(A + dt / 2 * k1); k3 <- f(A + dt / 2 * k2); k4 <- f(A + dt * k3)
    A + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  # integrate exactly to each requested time, in steps of at most h
  for (j in seq_along(times)) {
    if (times[j] <= lag) next
    span <- times[j] - t
    n <- max(1, ceiling(span / h))
    for (i in seq_len(n)) A <- rk4(A, span / n)
    t <- times[j]
    sp[j] <- A[2] / 517 * 1000; cn[j] <- A[4] / 189 * 1000
  }
  list(sp = sp, cn = cn)
}

test_that("100 mg: both curves match an independent integration of Figure 1", {
  r <- do.call(simulateDrugsWithCovariates,
               c(list(data.frame(Drug = "spironolactone", Time = 0, Dose = 100,
                                 Units = "mg PO"), events),
                 cohort, list(72 * 60, FALSE)))
  s <- r$spironolactone$wide; cn <- r$canrenone$wide
  ref <- odeRef(100, s$Time / 60)
  expect_lt(max(abs(s$Plasma - ref$sp)) / max(ref$sp), 1e-4)
  refC <- odeRef(100, cn$Time / 60)
  expect_lt(max(abs(cn$Plasma - refC$cn)) / max(refC$cn), 1e-4)
  # the header's figures: spironolactone 137 ng/mL at 0.56 h, canrenone 98
  # ng/mL at 2.3 h (CaroSpir label: tmax 0.5-1.5 h and 2.5-5 h)
  expect_equal(max(s$Plasma), 136.6, tolerance = 0.005)
  expect_equal(max(cn$Plasma), 97.6, tolerance = 0.005)
  expect_true(all(s$Plasma[s$Time < 0.156 * 60] == 0))
})

test_that("half-lives: spironolactone 0.8 and 7.8 h, canrenone 1.3 and 29.8 h", {
  hl <- function(v1, v2, cl, q) {
    k10 <- cl / v1; k12 <- q / v1; k21 <- q / v2; a <- k10 + k12 + k21
    log(2) / (c(a + sqrt(a^2 - 4 * k10 * k21), a - sqrt(a^2 - 4 * k10 * k21)) / 2)
  }
  expect_equal(hl(517, 777, 340.6, 89.9), c(0.806, 7.82), tolerance = 0.002)
  expect_equal(hl(189, 448, 17, 60), c(1.338, 29.81), tolerance = 0.002)
})

test_that("anchored at the cohort, scaled by fat-free mass", {
  size <- pkSizeFactors(90, 180, 50, "male", TRUE, legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, SPIRONOLACTONE_COHORT))
  p <- getDrugPK("spironolactone", 90, 180, 50, "male")$PK$default
  expect_equal(p$v1, 517 * size$volume)
  expect_equal(p$cl1 * 60, 340.6 * size$clearance, tolerance = 1e-9)
  m <- getDrugPK("canrenone", 90, 180, 50, "male")$PK$default
  expect_equal(m$cl1 * 60, 17 * size$clearance, tolerance = 1e-9)
})

test_that("units: oral, an antihypertensive; canrenone is not dosed", {
  d <- getDrugDefaults("spironolactone")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO qd", "mg PO bid"))
  expect_equal(d$Category, "Antihypertensives")
  dd <- getDrugDefaultsGlobal()
  expect_true(is.na(dd$Category[dd$Drug == "canrenone"]) ||
                !nzchar(dd$Category[dd$Drug == "canrenone"]))
})
