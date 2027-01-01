# Published between-patient variability (R/pkVariability.R)

test_that("the registry is well formed", {
  x <- pkVariabilityTable()
  expect_true(nrow(x) > 0)
  expect_named(x, c("drug", "parameter", "value", "scale", "printed_as",
                    "source", "pmid", "verification", "notes"))
  diag_rows <- x[x$scale != PK_VARIABILITY_COVARIANCE_SCALE, ]
  cov_rows  <- x[x$scale == PK_VARIABILITY_COVARIANCE_SCALE, ]
  # a diagonal row is either a PK set field the multipliers reach, or the
  # residual (recorded, never used), on a known diagonal scale, and positive
  expect_true(all(diag_rows$parameter %in%
                    c(PK_MULTIPLIER_PARAMETERS, "residual_proportional")))
  expect_true(all(diag_rows$scale %in% PK_VARIABILITY_SCALES))
  expect_true(all(is.finite(diag_rows$value) & diag_rows$value > 0))
  # a covariance row names a pair "a:b" of two distinct sampled parameters, and
  # its value is finite and non-zero (a covariance may be of either sign)
  if (nrow(cov_rows)) {
    pr <- strsplit(cov_rows$parameter, ":", fixed = TRUE)
    expect_true(all(lengths(pr) == 2))
    expect_true(all(vapply(pr, function(p)
      all(p %in% PK_MULTIPLIER_PARAMETERS) && p[1] != p[2], logical(1))))
    expect_true(all(is.finite(cov_rows$value) & cov_rows$value != 0))
  }
  expect_true(all(nzchar(x$source)))
  # a row claiming it was read names the paper it was read in
  read <- x[x$verification %in% PK_VARIABILITY_READ, ]
  expect_true(all(!is.na(read$pmid) & read$pmid > 0))
  # every row says how far it can be trusted, in one of the registry's words
  expect_true(all(x$verification %in% c(PK_VARIABILITY_PRIOR, "pending_verification")))
  # a re-estimate names the document that records how it was made
  made <- x[x$verification %in% PK_VARIABILITY_REESTIMATED, ]
  expect_true(all(grepl("docs/", made$source, fixed = TRUE)))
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
  # covariance CL-V1 (0.074) IS carried, as a separate omega_covariance row
  # (cl1:v1); the diagonal rows are the three cv_percent ones below.
  x <- pkVariabilityTable()
  g <- x[x$drug == "gentamicin", ]
  diag_g <- g[g$scale == "cv_percent", ]
  expect_equal(diag_g$value[diag_g$parameter == "cl1"], 36.3)
  expect_equal(diag_g$value[diag_g$parameter == "v1"], 32.4)
  expect_equal(diag_g$value[diag_g$parameter == "residual_proportional"], 30.6)
  expect_true(all(diag_g$verification == "read_full_text"))
  expect_true(all(g$pmid == 32785707))
  # exactly one covariance row, cl1:v1 = 0.074, read in the source
  cov_g <- g[g$scale == PK_VARIABILITY_COVARIANCE_SCALE, ]
  expect_equal(nrow(cov_g), 1L)
  expect_equal(cov_g$parameter, "cl1:v1")
  expect_equal(cov_g$value, 0.074)
  expect_equal(cov_g$verification, "read_full_text")
})

test_that("gentamicin's Omega carries the published CL-V1 covariance", {
  # the first registry drug with an off-diagonal: the matrix diagonal is the
  # per-parameter omegas squared, the off-diagonal is the printed covariance
  # 0.074, and the implied correlation is Smit's reported ~0.67.
  Omega <- pkVariabilityOmegaMatrix("gentamicin")
  expect_true(is.matrix(Omega))
  expect_setequal(rownames(Omega), c("cl1", "v1"))
  expect_equal(Omega, t(Omega))                       # symmetric
  sd <- pkVariabilityOmega("gentamicin")
  expect_equal(diag(Omega), sd[rownames(Omega)]^2)    # diagonal = omega^2
  expect_equal(Omega["cl1", "v1"], 0.074)             # off-diagonal, read
  r <- Omega["cl1", "v1"] / sqrt(Omega["cl1", "cl1"] * Omega["v1", "v1"])
  expect_equal(unname(r), 0.666, tolerance = 2e-3)    # Smit's reported ~0.67
})

test_that("a drug with no published off-diagonal has a diagonal Omega", {
  # every registry drug but gentamicin: the matrix is strictly diagonal, so the
  # correlated draw in targetAttainment() reduces to the independent one and no
  # such drug's attainment moves.
  for (d in c("cefazolin", "cefepime", "tobramycin", "amikacin")) {
    Omega <- pkVariabilityOmegaMatrix(d)
    off <- Omega; diag(off) <- 0
    expect_true(all(off == 0))
    expect_equal(diag(Omega), pkVariabilityOmega(d)[rownames(Omega)]^2)
  }
  expect_null(pkVariabilityOmegaMatrix("propofol"))   # no row at all
})

test_that("a malformed covariance row is refused rather than used", {
  base <- data.frame(
    drug = "d", parameter = c("cl1", "v1"), value = c(30, 40),
    scale = "cv_percent", printed_as = "", source = "s", pmid = 1,
    verification = "read_full_text", notes = "", stringsAsFactors = FALSE)
  cov <- function(parameter, value = 0.05) rbind(base, data.frame(
    drug = "d", parameter = parameter, value = value,
    scale = PK_VARIABILITY_COVARIANCE_SCALE, printed_as = "", source = "s",
    pmid = 1, verification = "read_full_text", notes = "",
    stringsAsFactors = FALSE))
  bad <- function(x) {
    testthat::local_mocked_bindings(pkVariabilityTable = function() x)
    pkVariabilityOmegaMatrix("d")
  }
  # a pair that is not two fields
  expect_error(bad(cov("cl1:v1:v2")), "pair")
  # a parameter that is not a sampled between-patient parameter
  expect_error(bad(cov("cl1:cl3")), "not a sampled")
  # a covariance of a parameter with itself
  expect_error(bad(cov("cl1:cl1")), "itself")
  # an off-diagonal too large for its diagonal: |correlation| >= 1, not PD
  expect_error(bad(cov("cl1:v1", value = 1)), "positive definite")
  # a well-formed covariance is accepted, of either sign
  Omega <- bad(cov("cl1:v1", value = -0.05))
  expect_equal(Omega["cl1", "v1"], -0.05)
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

# ---- The starting priors of a drug's monitoring page ---------------------

test_that("a drug's rows give the update's three starting priors, as the CVs the sliders hold", {
  rows <- data.frame(
    drug = "adrug", parameter = c("cl1", "v1", "v2", "residual_proportional", "cl1:v1"),
    value = c(25, 0.3, 0.16, 20, 0.02),
    scale = c("cv_percent", "omega_sd", "omega_variance", "cv_percent", PK_VARIABILITY_COVARIANCE_SCALE),
    printed_as = c("CL", "V1", "V2", "prop", "cov"), source = "a paper", pmid = 1,
    verification = "read_full_text", notes = "", stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  prior <- pkVariabilityPrior("adrug")
  expect_named(prior, c("clearance", "volume", "residual"))
  # a per cent CV is the slider's own scale: it comes back as printed
  expect_equal(prior$clearance$cv, 25)
  expect_equal(prior$residual$cv, 20)
  # a log-scale SD is the exact log-normal CV, the inverse of bayesianSD()
  expect_equal(prior$volume$cv, 100 * sqrt(exp(0.3^2) - 1))
  expect_equal(bayesianSD(prior$volume$cv), 0.3)
  expect_identical(prior$volume[c("parameter", "printed", "source", "verification")],
                   list(parameter = "v1", printed = "V1", source = "a paper",
                        verification = "read_full_text"))
  # a variance, where the central volume has none
  noV1 <- rows[rows$parameter != "v1", ]
  testthat::local_mocked_bindings(pkVariabilityTable = function() noV1)
  expect_equal(pkVariabilityPrior("adrug")$volume$cv, 100 * sqrt(exp(0.16) - 1))
  expect_identical(pkVariabilityPrior("adrug")$volume$parameter, "v2")
  # only what a drug has
  onlyResidual <- rows[rows$parameter == "residual_proportional", ]
  testthat::local_mocked_bindings(pkVariabilityTable = function() onlyResidual)
  prior <- pkVariabilityPrior("adrug")
  expect_null(prior$clearance)
  expect_null(prior$volume)
  expect_equal(prior$residual$cv, 20)
  expect_null(pkVariabilityPrior("another"))
  # a covariance alone is no prior
  onlyCov <- rows[rows$parameter == "cl1:v1", ]
  testthat::local_mocked_bindings(pkVariabilityTable = function() onlyCov)
  expect_null(pkVariabilityPrior("adrug"))
})

test_that("a prior is refused from a malformed registry, as an omega is", {
  row <- function(...) {
    r <- data.frame(drug = "adrug", parameter = "cl1", value = 25, scale = "cv_percent",
                    printed_as = "", source = "s", pmid = 1, verification = "read_full_text",
                    notes = "", stringsAsFactors = FALSE)
    args <- list(...)
    for (n in names(args)) r[[n]] <- args[[n]]
    r
  }
  twice <- rbind(row(), row(value = 30))
  testthat::local_mocked_bindings(pkVariabilityTable = function() twice)
  expect_error(pkVariabilityPrior("adrug"), "more than once")
  unknown <- row(scale = "sd_of_something")
  testthat::local_mocked_bindings(pkVariabilityTable = function() unknown)
  expect_error(pkVariabilityPrior("adrug"), "unknown variability scale")
  for (bad in c(0, -5, Inf)) {
    negative <- row(value = bad, scale = "omega_sd")
    testthat::local_mocked_bindings(pkVariabilityTable = function() negative)
    expect_error(pkVariabilityPrior("adrug"), "not finite and positive")
  }
})

test_that("a re-estimate starts a monitoring page and is never a target attainment's omega", {
  # amiodarone: this project's re-estimate on the paper's own patients
  # (docs/bayesian-tdm-review/amiodarone.md), which no source prints
  x <- pkVariabilityTable()
  amio <- x[x$drug == "amiodarone", ]
  expect_true(nrow(amio) > 0 && all(amio$verification == PK_VARIABILITY_REESTIMATED))
  expect_false(is.null(pkVariabilityPrior("amiodarone")))
  # the probability of target attainment takes only what was read in a source
  expect_null(pkVariabilityOmega("amiodarone"))
  expect_null(pkVariabilityOmegaMatrix("amiodarone"))
  expect_false("amiodarone" %in% targetAttainmentCandidates(c("amiodarone", "cefazolin")))
  expect_false("amiodarone" %in% apiAttainmentDrugs())
  # and says why, in words that are true of it: it is not waiting to be read
  expect_false(pkVariabilityPending("amiodarone"))
  expect_true(pkVariabilityReestimated("amiodarone"))
  expect_identical(targetAttainmentProblem("amiodarone"), paste(
    "its between-patient variability is this project's own re-estimate,",
    "not a value read in a published source"))
  # the three words stay apart: a drug read in its source is neither
  expect_false(pkVariabilityReestimated("cefazolin"))
  expect_false(pkVariabilityPending("cefazolin"))
  expect_false(pkVariabilityReestimated("propofol"))
  # a drug with both kinds of row is a drug that was read
  both <- rbind(amio[amio$parameter == "cl1", ],
                transform(amio[amio$parameter == "v2", ], verification = "read_full_text"))
  testthat::local_mocked_bindings(pkVariabilityTable = function() both)
  expect_false(pkVariabilityReestimated("amiodarone"))
  expect_equal(names(pkVariabilityOmega("amiodarone")), "v2")
})

test_that("every drug with rows the registry can use gives a prior the sliders can start from", {
  x <- pkVariabilityTable()
  for (drug in unique(x$drug[x$verification %in% PK_VARIABILITY_PRIOR])) {
    prior <- pkVariabilityPrior(drug)
    expect_false(is.null(prior), info = drug)
    for (what in names(prior)) if (!is.null(prior[[what]]))
      expect_true(is.finite(prior[[what]]$cv) && prior[[what]]$cv > 0 && prior[[what]]$cv < 500,
                  info = paste(drug, what))
  }
  # the five drugs read on the PDF, as the CVs their sources print
  expect_equal(pkVariabilityPrior("cefazolin")$clearance$cv, 25.6)
  expect_equal(pkVariabilityPrior("cefazolin")$volume$cv, 44.2)
  expect_equal(pkVariabilityPrior("cefazolin")$residual$cv, 20.9)
  # tobramycin's are variances: 0.095 on clearance is a CV of 31.6%
  expect_equal(round(pkVariabilityPrior("tobramycin")$clearance$cv, 1), 31.6)
  expect_identical(pkVariabilityPrior("amikacin")$volume$parameter, "v1")
})

