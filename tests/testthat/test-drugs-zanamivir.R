# Zanamivir, intravenous (R/drugs_zanamivir.R): Zuo 2020, Table 2 and the
# Methods' creatinine clearance.  Drafted by Claude Code, 2026-12-01.
# Expectations are computed here from the paper, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

# Zuo's CrCL: Cockcroft-Gault from 13 years; Schwartz 1987 (k 0.45 under 1
# year, 0.55 from 1) below, de-indexed by Mosteller BSA
crcl <- function(w, h, age, male, scr) {
  if (age < 13) return((if (age < 1) 0.45 else 0.55) * h / scr * sqrt(w * h / 3600) / 1.73)
  (140 - age) * w / (72 * scr) * (if (male) 1 else 0.85)
}
renal <- function(c) if (c >= 97) 1 else 1 + (c - 97) * 0.00929

test_that("switch off: Table 2, with the influenza factor and the renal hinge", {
  for (p in list(c(70, 170, 40, 0.9), c(100, 180, 60, 2.5), c(50, 160, 80, 1.2),
                 c(18, 110, 5, 0.4), c(8, 70, 0.5, 0.3))) {
    z <- zanamivir(p[1], p[2], p[3], "male", adjustToFFM = FALSE, creatinine = p[4])$PK$default
    expect_equal(z$cl1 * 60, 6.82 * 0.756 * renal(crcl(p[1], p[2], p[3], TRUE, p[4])),
                 tolerance = 1e-10)
    expect_equal(z$v1, 12.3 * (p[1] / 70)^0.711)
    expect_equal(z$v2, 6.52 * (p[1] / 70)^0.711)
    expect_equal(z$cl2 * 60, 4.82 * (p[1] / 70)^0.658)
  }
  # the whole parameter set at the reference patient (70 kg, CrCL above the
  # hinge): CL 6.82 x 0.756 L/h and Q 4.82 L/h, in L/min
  ref <- zanamivir(70, 170, 40, "male", adjustToFFM = FALSE, creatinine = 0.9)$PK$default
  expect_equal(ref, list(v1 = 12.3, v2 = 6.52, v3 = 1, cl1 = 6.82 * 0.756 / 60,
                         cl2 = 4.82 / 60, cl3 = 0))
  # no clearance is left below zero: at a creatinine clearance of 0 the
  # hinge leaves 1 - 97 x 0.00929 of it
  z <- zanamivir(70, 170, 40, "male", adjustToFFM = FALSE, creatinine = 1e4)$PK$default
  expect_gt(z$cl1, 0)
  # an adolescent: Cockcroft-Gault on his own creatinine, as the source
  # applied it (13 years, 40 kg, 0.7 mg/dL: 101 mL/min, above the hinge)
  z <- zanamivir(40, 155, 13, "male", adjustToFFM = FALSE, creatinine = 0.7)$PK$default
  expect_equal(crcl(40, 155, 13, TRUE, 0.7), (140 - 13) * 40 / (72 * 0.7))
  expect_equal(z$cl1 * 60, 6.82 * 0.756)
})

test_that("switch on: the weight terms and the creatinine clearance at pkWeight", {
  size <- pkSizeFactors(110, 175, 50, "female", TRUE, legacyVolume = 1, legacyClearance = 1)
  w <- size$pkWeight
  z <- zanamivir(110, 175, 50, "female", creatinine = 1.4)$PK$default
  expect_equal(z$v1, 12.3 * (w / 70)^0.711, tolerance = 1e-10)
  expect_equal(z$cl2 * 60, 4.82 * (w / 70)^0.658, tolerance = 1e-10)
  expect_equal(z$cl1 * 60, 6.82 * 0.756 * renal(crcl(w, 175, 50, FALSE, 1.4)), tolerance = 1e-10)
  # pinned, so a change in the fat-free-mass weight shows here as well
  expect_equal_rounded(c(cl = 3.255966, v1 = 12.98516, q = 5.067974, v2 = 6.883191),
                       c(cl = z$cl1 * 60, v1 = z$v1, q = z$cl2 * 60, v2 = z$v2))
})

test_that("the source's typical infected adult: CL 5.16 L/h, Vss 18.8 L, half-life about 3.2 h", {
  z <- zanamivir(70, 170, 40, "male", adjustToFFM = FALSE, creatinine = 0.9)$PK$default
  expect_equal(z$cl1 * 60, 5.16, tolerance = 2e-3)
  expect_equal(z$v1 + z$v2, 18.8, tolerance = 2e-3)
  expect_equal_rounded(c(cl1 = 5.15592, vss = 18.82), c(cl1 = z$cl1 * 60, vss = z$v1 + z$v2))
  # the terminal half-life from a simulated washout; the source's 3.2 h is
  # the median of its individual estimates, so within 10%
  sim <- simulateDrugsWithCovariates(
    data.frame(Drug = "zanamivir", Time = 0, Dose = 600, Units = "mg",
               stringsAsFactors = FALSE),
    ev, 70, 170, 40, "male", 1440, FALSE, adjustToFFM = FALSE, creatinine = 0.9)$zanamivir$wide
  a <- stats::approx(sim$Time, sim$Plasma, c(600, 1200))$y
  th <- 600 / log(a[1] / a[2]) * log(2) / 60
  expect_lt(abs(th / 3.2 - 1), 0.10)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "zanamivir", ]
  expect_true(all(c("mg", "mg/hr", "mg bid", "mg/kg bid") %in% unlist(row$Units)))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
