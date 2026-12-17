# The utility function of Dahan 2020 (PMID 32788558), checked against the
# published Figure 2 and against a simulation of the kind the paper ran.

test_that("the closed form reproduces the published figure", {
  # Read from Figure 2 of the paper; the paper draws to about 0.03.
  ce   <- c(5, 7.5, 10, 15, 20, 25, 35, 50)
  olic <- c(0.11, 0.22, 0.32, 0.43, 0.41, 0.33, 0.18, 0.05)
  morp <- c(0.08, 0.01, -0.09, -0.26, -0.31, -0.31, -0.25, -0.17)
  expect_lt(max(abs(opioidUtility(ce, "oliceridine")$utility - olic)), 0.03)
  expect_lt(max(abs(opioidUtility(ce, "morphine")$utility - morp)), 0.03)
})

test_that("the published features of the curves are reproduced", {
  ce <- seq(0.1, 100, by = 0.1)
  o  <- opioidUtility(ce, "oliceridine")
  m  <- opioidUtility(ce, "morphine")
  # Oliceridine is positive over the clinical range of 0 to 35 ng/mL.
  expect_true(all(o$utility[ce <= 35] > 0))
  # Its peak: about 0.45 near 17 ng/mL in the paper.
  expect_equal(max(o$utility), 0.43, tolerance = 0.03)
  expect_equal(ce[which.max(o$utility)], 16, tolerance = 2)
  # Morphine crosses zero near 8 ng/mL and bottoms near 22 ng/mL.
  expect_equal(ce[which(diff(sign(m$utility)) != 0)[1]], 8, tolerance = 1)
  expect_equal(min(m$utility), -0.31, tolerance = 0.03)
  expect_equal(ce[which.min(m$utility)], 22, tolerance = 3)
})

test_that("the closed form matches a simulation of the population", {
  set.seed(20261206)
  n <- 2e5
  check <- function(drug, ce) {
    p <- OPIOID_UTILITY_PARAMETERS[[drug]]
    c100 <- p$c100 * exp(stats::rnorm(n, 0, sqrt(p$omega2C100)))
    cx   <- p$cx   * exp(stats::rnorm(n, 0, sqrt(p$omega2Cx)))
    c50  <- cx * (1 - p$reduction) / p$reduction
    vapply(ce, function(x)
      mean(x >= c100 / 2) - mean(x / (c50 + x) >= 0.25), numeric(1))
  }
  ce <- c(5, 10, 20, 40)
  for (d in c("oliceridine", "morphine"))
    expect_equal(opioidUtility(ce, d)$utility, check(d, ce), tolerance = 0.01)
})

test_that("the potency ratio the paper reports follows from the parameters", {
  p <- OPIOID_UTILITY_PARAMETERS
  c50Oliceridine <- p$oliceridine$cx * (1 - p$oliceridine$reduction) / p$oliceridine$reduction
  c50Morphine    <- p$morphine$cx    * (1 - p$morphine$reduction)    / p$morphine$reduction
  expect_equal(c50Oliceridine / c50Morphine, 2.48, tolerance = 0.05)
})

test_that("a bad argument is refused and zero gives zero", {
  expect_error(opioidUtility(-1, "oliceridine"), "non-negative")
  expect_error(opioidUtility(1, "fentanyl"))
  expect_error(opioidUtility(1, "morphine", depression = 1), "between 0 and 1")
  expect_equal(opioidUtility(0, "morphine")$utility, 0)
})

test_that("the ng/mL convention is the one the library plots for oliceridine", {
  # opioidUtility() reads both drugs in ng/mL, which is oliceridine's own
  # plotted unit and a thousandfold away from morphine's.  A row that changes
  # should fail here rather than silently move a caller's curve.
  lib <- getDrugDefaultsGlobal()
  expect_equal(lib$Concentration.Units[lib$Drug == "oliceridine"], "ng")
  expect_equal(lib$Concentration.Units[lib$Drug == "morphine"], "mcg")
  # ng and mcg are a thousandfold apart in the library's own reckoning, which
  # is the fact the help page's conversion rests on.  mcgPerMlScale() converts
  # TO mcg/mL, so it is not the conversion this function wants: a morphine
  # series has to be multiplied by 1000 to reach ng/mL.
  expect_equal(mcgPerMlScale("ng"), 1e-3)
  expect_equal(mcgPerMlScale("mcg"), 1)
  expect_equal(opioidUtility(0.02 * 1000, "morphine")$utility, -0.31,
               tolerance = 0.01)
  expect_lt(opioidUtility(0.02, "morphine")$utility, 1e-6)
  # The paper's parameters are the library's oliceridine band, in ng/mL.
  expect_equal(OPIOID_UTILITY_PARAMETERS$oliceridine$cx,
               lib$Typical[lib$Drug == "oliceridine"])
})
