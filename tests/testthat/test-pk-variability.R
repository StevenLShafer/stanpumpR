# Published between-patient variability (R/pkVariability.R)

test_that("the registry is well formed", {
  x <- pkVariabilityTable()
  expect_true(nrow(x) > 0)
  expect_named(x, c("drug", "parameter", "value", "scale", "printed_as",
                    "source", "pmid", "verification", "notes"))
  # every parameter is either a PK set field the multipliers reach, or the
  # residual, which is recorded and never used
  expect_true(all(x$parameter %in% c(PK_MULTIPLIER_PARAMETERS, "residual_proportional")))
  expect_true(all(x$scale %in% PK_VARIABILITY_SCALES))
  expect_true(all(is.finite(x$value) & x$value > 0))
  expect_true(all(nzchar(x$source)))
  # a row claiming it was read names the paper it was read in
  read <- x[x$verification %in% PK_VARIABILITY_READ, ]
  expect_true(all(!is.na(read$pmid) & read$pmid > 0))
  # no drug names one parameter twice
  expect_equal(anyDuplicated(paste(x$drug, x$parameter)), 0L)
})

test_that("cefazolin carries Komatsu's Table 3, as per cent CV", {
  # Read on the PDF of the corrected version (the article was published
  # 21 May 2024 with an error in the Table 3 column headings and corrected
  # on 30 May 2024), 2026-12-17.  Table 3's "Between-subject variability"
  # block, column "Estimate".
  x <- pkVariabilityTable()
  cfz <- x[x$drug == "cefazolin", ]
  expect_equal(cfz$value[cfz$parameter == "cl1"], 25.6)   # CL (% CV)
  expect_equal(cfz$value[cfz$parameter == "v1"], 44.2)    # Vc (% CV)
  expect_equal(cfz$value[cfz$parameter == "cl2"], 45.2)   # Q  (% CV)
  expect_equal(cfz$value[cfz$parameter == "v2"], 20.9)    # Vp (% CV)
  expect_equal(cfz$value[cfz$parameter == "residual_proportional"], 20.9)
  expect_true(all(cfz$scale == "cv_percent"))
  expect_true(all(cfz$verification == "read_full_text"))
})

test_that("a per cent CV becomes a log-scale SD, and the residual is left out", {
  omega <- pkVariabilityOmega("cefazolin")
  # the parameters the multipliers reach, and nothing else: the residual row
  # is recorded in the CSV and must not reach a sampler
  expect_setequal(names(omega), c("cl1", "v1", "cl2", "v2"))
  expect_equal(unname(omega[["cl1"]]), bayesianSD(25.6))
  expect_equal(unname(omega[["v1"]]), bayesianSD(44.2))
  # and bayesianSD is the log-normal conversion, not the CV itself
  expect_equal(unname(omega[["cl1"]]), sqrt(log(1 + 0.256^2)))
  expect_true(all(omega > 0 & is.finite(omega)))
})

test_that("cefepime carries Barreto's Table 3, as per cent CV", {
  # Barreto 2023 (BLOOM, PMID 37882514), read on the PDF 2026-12-26.  Table 3's
  # "Standard deviation of the random effects" block, column "CV%".  Q and V2
  # were fixed with no interindividual variability (Results, p5), so only
  # clearance and central volume carry a row.
  x <- pkVariabilityTable()
  cfp <- x[x$drug == "cefepime", ]
  expect_equal(cfp$value[cfp$parameter == "cl1"], 23.9)  # omega CL1 (CV%)
  expect_equal(cfp$value[cfp$parameter == "v1"], 43.2)   # omega V1  (CV%)
  expect_equal(cfp$value[cfp$parameter == "residual_proportional"], 27)
  expect_true(all(cfp$scale == "cv_percent"))
  expect_true(all(cfp$verification == "read_full_text"))
  expect_true(all(cfp$pmid == 37882514))
  # the recorded CV% reproduces the paper's own printed log-SD (0.24, 0.41) to
  # its two decimals, which is the scale cross-check the registry rules demand
  expect_equal(round(bayesianSD(23.9), 2), 0.24)
  expect_equal(round(bayesianSD(43.2), 2), 0.41)
})

test_that("cefepime's omega reaches clearance and central volume only", {
  omega <- pkVariabilityOmega("cefepime")
  expect_setequal(names(omega), c("cl1", "v1"))
  expect_equal(unname(omega[["cl1"]]), bayesianSD(23.9))
  expect_equal(unname(omega[["v1"]]), bayesianSD(43.2))
  expect_true(all(omega > 0 & is.finite(omega)))
})

test_that("tobramycin carries Conil's Table 2 variances, on the variance scale", {
  # Conil 2011 (ICU, PMID 21143502), Table 2 final model (n=49), read on the
  # page image (PDF p5) 2026-12-27.  The footnote defines Omega as the VARIANCE
  # representing the inter-individual variability, so these are recorded on the
  # omega_variance scale, not as per cent CV -- the first registry drug to need
  # it.  Q and V2 had no estimable between-subject variability (Omega fixed).
  x <- pkVariabilityTable()
  tob <- x[x$drug == "tobramycin", ]
  expect_equal(tob$value[tob$parameter == "cl1"], 0.095)  # Omega 1 (variance)
  expect_equal(tob$value[tob$parameter == "v1"], 0.045)   # Omega 2 (variance)
  expect_equal(tob$value[tob$parameter == "residual_proportional"], 23.5)
  expect_true(all(tob$scale[tob$parameter %in% c("cl1", "v1")] == "omega_variance"))
  expect_true(all(tob$verification == "read_full_text"))
  expect_true(all(tob$pmid == 21143502))
})

test_that("tobramycin's omega is the square root of the printed variance", {
  # omega_variance converts by sqrt(), so the printed variance 0.095 / 0.045
  # becomes the log-scale SD; the residual row is filtered out, as for cefepime.
  omega <- pkVariabilityOmega("tobramycin")
  expect_setequal(names(omega), c("cl1", "v1"))
  expect_equal(unname(omega[["cl1"]]), sqrt(0.095))
  expect_equal(unname(omega[["v1"]]), sqrt(0.045))
  expect_true(all(omega > 0 & is.finite(omega)))
})

test_that("amikacin carries Tod's Table 4 per cent CVs on all four parameters", {
  # Tod 1998 (febrile neutropenic, PMID 9559795), Table 4, read on the page
  # image (PDF p4, printed 852) 2026-12-27.  The IIV column is a coefficient of
  # variation (footnote a) with no omega^2 printed, so it is recorded on the
  # cv_percent scale; the two CV conventions differ by at most 2.3% of the CV
  # at these sizes.  Unlike tobramycin, the model has estimable IIV on all four
  # disposition parameters (CL, V1, CLD, Vt).
  x <- pkVariabilityTable()
  am <- x[x$drug == "amikacin", ]
  expect_equal(am$value[am$parameter == "cl1"], 21)   # CL
  expect_equal(am$value[am$parameter == "v1"], 15)    # V1
  expect_equal(am$value[am$parameter == "cl2"], 30)   # CLD
  expect_equal(am$value[am$parameter == "v2"], 25)    # Vt
  expect_true(all(am$scale == "cv_percent"))
  expect_true(all(am$verification == "read_full_text"))
  expect_true(all(am$pmid == 9559795))
})

test_that("amikacin's omega reaches all four disposition parameters", {
  # cv_percent converts by bayesianSD(); the model carries CLD as cl2 and Vt as
  # v2, so all four are sampled (tobramycin returns cl1 and v1 only).
  omega <- pkVariabilityOmega("amikacin")
  expect_setequal(names(omega), c("cl1", "v1", "cl2", "v2"))
  expect_equal(unname(omega[["cl1"]]), bayesianSD(21))
  expect_equal(unname(omega[["v1"]]), bayesianSD(15))
  expect_equal(unname(omega[["cl2"]]), bayesianSD(30))
  expect_equal(unname(omega[["v2"]]), bayesianSD(25))
  expect_true(all(omega > 0 & is.finite(omega)))
})

test_that("gentamicin carries Smit's Table 2 per cent CVs, the formula printed", {
  # Smit 2020 (real-world obese, PMID 32785707), Table 2 (p3289), read on the
  # page image 2026-12-27.  Footnote c states the per cent is 100*sqrt(exp(
  # omega^2)-1), the exact log-normal CV, so cv_percent is right and the formula
  # is printed (unlike amikacin).  Q and V2 have no IIV.  The off-diagonal
  # covariance CL-V1 (0.074) is recorded in the digest card and NOT here; the
  # registry samples the marginals independently (a covariance column is a
  # planned separate change).
  x <- pkVariabilityTable()
  g <- x[x$drug == "gentamicin", ]
  expect_equal(g$value[g$parameter == "cl1"], 36.3)
  expect_equal(g$value[g$parameter == "v1"], 32.4)
  expect_equal(g$value[g$parameter == "residual_proportional"], 30.6)
  expect_true(all(g$scale == "cv_percent"))
  expect_true(all(g$verification == "read_full_text"))
  expect_true(all(g$pmid == 32785707))
})

test_that("gentamicin's omega recovers the printed log-SD on clearance and V1", {
  # cv_percent via bayesianSD recovers the exact printed omega because Smit used
  # the log-normal CV formula (footnote c): sqrt(0.1238) and sqrt(0.0998).  Q
  # and V2 had no estimable IIV, so only cl1 and v1 are returned.
  omega <- pkVariabilityOmega("gentamicin")
  expect_setequal(names(omega), c("cl1", "v1"))
  expect_equal(unname(omega[["cl1"]]), bayesianSD(36.3))
  expect_equal(unname(omega[["v1"]]), bayesianSD(32.4))
  # the card's omega^2 (0.1238, 0.0998) is a 4-dp rounding of the exact value,
  # so these cross-checks are loose to that rounding.
  expect_equal(unname(omega[["cl1"]]), sqrt(0.1238), tolerance = 1e-3)
  expect_equal(unname(omega[["v1"]]), sqrt(0.0998), tolerance = 1e-3)
  expect_true(all(omega > 0 & is.finite(omega)))
})

test_that("only a row read in its source is used", {
  # a drug with no row at all
  expect_null(pkVariabilityOmega("propofol"))
  expect_false(pkVariabilityPending("propofol"))
  pending <- data.frame(
    drug = "testdrug", parameter = c("cl1", "v1"), value = c(30, 40),
    scale = "cv_percent", printed_as = "CL;V", source = "a paper", pmid = 1,
    verification = "pending_verification", notes = "", stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(pkVariabilityTable = function() pending)
  expect_null(pkVariabilityOmega("testdrug"))
  expect_true(pkVariabilityPending("testdrug"))
  # the same rows, read, are used
  expect_equal(pkVariabilityOmega("testdrug", verified = FALSE),
               c(cl1 = bayesianSD(30), v1 = bayesianSD(40)))
})

test_that("each scale converts as its name says", {
  one <- function(scale, value) {
    testthat::local_mocked_bindings(pkVariabilityTable = function() data.frame(
      drug = "d", parameter = "cl1", value = value, scale = scale,
      printed_as = "", source = "s", pmid = 1, verification = "read_full_text",
      notes = "", stringsAsFactors = FALSE))
    unname(pkVariabilityOmega("d"))
  }
  expect_equal(one("omega_sd", 0.3), 0.3)
  expect_equal(one("omega_variance", 0.09), 0.3)
  expect_equal(one("cv_percent", 30), bayesianSD(30))
  # a variance read as a CV, or the reverse, is a 15-fold error on the spread:
  # this is why the scale is a column and not an assumption
  expect_gt(one("cv_percent", 25.6) / one("omega_variance", 25.6), 0)
  expect_lt(one("cv_percent", 25.6), one("omega_variance", 25.6))
})

test_that("a malformed registry is refused rather than used", {
  bad <- function(x) {
    testthat::local_mocked_bindings(pkVariabilityTable = function() x)
    pkVariabilityOmega("d")
  }
  row <- data.frame(drug = "d", parameter = "cl1", value = 30, scale = "cv_percent",
                    printed_as = "", source = "s", pmid = 1,
                    verification = "read_full_text", notes = "",
                    stringsAsFactors = FALSE)
  expect_error(bad(rbind(row, row)), "more than once")
  expect_error(bad(transform(row, scale = "percent")), "unknown variability scale")
  expect_error(bad(transform(row, value = 0)), "finite and positive")
})
