# Piperacillin (R/drugs_piperacillin.R): Kong 2025's pooled two-compartment
# model.  Drafted by Claude Code, 2026-11-13.  Expectations are computed here
# from the source's NONMEM control stream (ESM3) and Table 3, not from the
# drug file.

kong <- function(wt, pmaYears, scr) {
  ref <- 35 + 40 / 52
  mat <- function(p) p^3.35 / (p^3.35 + (54.2 / 52)^3.35)
  dec <- function(p) 1 - p^1.92 / (p^1.92 + 89.1^1.92)
  std <- function(p) exp(1.42 - 1.17 * (p / 100)^-0.5 - 0.203 * (p / 100)^-0.5 * log(p / 100))
  10.6 * (wt / 70)^0.75 * mat(pmaYears) / mat(ref) * dec(pmaYears) / dec(ref) *
    exp(-0.346 * (scr - std(pmaYears)))
}

test_that("the reference values of the abstract and the Discussion", {
  ref <- 35 + 40 / 52
  expect_equal(round(piperacillinScrStd(ref), 3), 0.829)        # "SCR of 0.83"
  expect_equal(round(piperacillinScrStd(30 + 40 / 52), 3), 0.773)
  expect_equal(piperacillinClearance(70, ref, piperacillinScrStd(ref)), 10.6)
  expect_equal(round(piperacillinClearance(70, 30 + 40 / 52, piperacillinScrStd(30 + 40 / 52)), 1), 11.0)
})

test_that("the control stream's equations, switch off", {
  set <- piperacillin(70, 170, 35, "male", adjustToFFM = FALSE,
                      creatinine = piperacillinScrStd(35 + 40 / 52))$PK$default
  expect_equal(set$v1, 10.4)
  expect_equal(set$v2, 11.6)
  expect_equal(set$cl2, 15.2 / 60)
  expect_equal(set$cl1, 10.6 / 60)
  set <- piperacillin(55, 160, 72, "female", adjustToFFM = FALSE, creatinine = 1.6)$PK$default
  expect_equal(set$cl1, kong(55, 72 + 40 / 52, 1.6) / 60)
  expect_equal(set$v1, 10.4 * 55 / 70)
  expect_equal(set$v2, 11.6 * 55 / 70)
  expect_equal(set$cl2, 15.2 * (55 / 70)^0.75 / 60)
})

test_that("a premature infant: postmenstrual age from the gestational age", {
  set <- piperacillin(2, 45, 2 / 52, "female", adjustToFFM = FALSE,
                      creatinine = 0.6, gestationalAge = 30)$PK$default
  expect_equal(set$cl1, kong(2, (30 + 2) / 52, 0.6) / 60)
  expect_true(is.finite(set$cl1) && set$cl1 > 0)
})

test_that("the creatinine is held at the adults' highest, 5.82 mg/dL", {
  at <- piperacillin(70, 170, 50, "male", adjustToFFM = FALSE, creatinine = 5.82)$PK$default$cl1
  above <- piperacillin(70, 170, 50, "male", adjustToFFM = FALSE, creatinine = 12)$PK$default$cl1
  expect_equal(above, at)
  expect_equal(at, kong(70, 50 + 40 / 52, 5.82) / 60)
})

test_that("switch on: the weight terms at the pharmacokinetic weight", {
  # 120 kg, 170 cm, 50 y man: fat-free-mass factor 1.3049067, so the
  # pharmacokinetic weight is 70 x 1.3049067 = 91.343469 kg (as the other
  # drugs' tests pin it), worked out here rather than by pkSizeFactors()
  w <- 70 * 1.3049067
  set <- piperacillin(120, 170, 50, "male", creatinine = 1)$PK$default
  expect_equal_rounded(set$cl1, kong(w, 50 + 40 / 52, 1) / 60)
  expect_equal_rounded(set$v1, 10.4 * 1.3049067)
  expect_equal_rounded(set$v2, 11.6 * 1.3049067)
  expect_equal_rounded(set$cl2, 15.2 * 1.3049067^0.75 / 60)
})

test_that("pregnancy: the assumed creatinine divided by 1.5 only when blank", {
  scr <- patientCreatinine(NULL, 30, "female")
  preg <- piperacillin(70, 165, 30, "female", adjustToFFM = FALSE, pregnant = TRUE)$PK$default$cl1
  expect_equal(preg, kong(70, 30 + 40 / 52, scr / PREGNANCY_GFR_FACTOR) / 60)
  expect_equal(piperacillin(70, 165, 30, "female", creatinine = 0.6, pregnant = TRUE)$PK$default$cl1,
               piperacillin(70, 165, 30, "female", creatinine = 0.6)$PK$default$cl1)
})

test_that("Zosyn is simulated as 8/9 of its weight of piperacillin (Shafer, 2026-11-18)", {
  events <- data.frame(Time = numeric(0), Event = character(0))
  # 4.5 g of Zosyn over 30 minutes is 4 g of piperacillin
  dt <- data.frame(Drug = "Zosyn", Time = c(0, 30), Dose = c(9, 0), Units = "g/hr")
  direct <- data.frame(Drug = "piperacillin", Time = c(0, 30), Dose = c(8000, 0), Units = "mg/hr")
  a <- simulateDrugsWithCovariates(dt, events, 70, 170, 40, "male", 480, FALSE)
  b <- simulateDrugsWithCovariates(direct, events, 70, 170, 40, "male", 480, FALSE)
  expect_identical(names(a), "piperacillin")
  expect_equal(a$piperacillin$wide, b$piperacillin$wide)
})

test_that("Zosyn offers the label's units; piperacillin is not dosed on its own", {
  dd <- getDrugDefaultsGlobal()
  units <- unlist(dd$Units[dd$Drug == "Zosyn"])
  expect_true(all(c("g", "g qid", "g tid", "mg/kg", "mg/kg tid", "mg/kg qid", "g/hr") %in% units))
  expect_true(all(combinationUnitOk("Zosyn", units)))
  expect_false(combinationUnitOk("Zosyn", "Plasma target"))
  expect_identical(combinationComponents("Zosyn"), "piperacillin")
  expect_false(isDosableDrug("piperacillin", dd))
  expect_false("piperacillin" %in% visibleDrugNames(FALSE, dd))
  expect_true("Zosyn" %in% visibleDrugNames(FALSE, dd))
  # The label's "112.5 mg/kg (100 mg piperacillin and 12.5 mg tazobactam)"
  x <- expandCombinationProducts(data.frame(Drug = "Zosyn", Time = 0, Dose = 112.5,
                                            Units = "mg/kg tid"))
  expect_equal(x$Dose, 100)
  expect_identical(as.character(x$Units), "mg/kg tid")
  expect_identical(combinationProductOf("piperacillin", data.frame(Drug = "Zosyn")), "Zosyn")
})

test_that("a link that dosed piperacillin before Zosyn is read as Zosyn", {
  dd <- getDrugDefaultsGlobal()
  r <- restoredDoseTable(list(Drug = rep("piperacillin", 4),
                              Time = c("0", "360", "720", "750"), Dose = c("4500", "4000", "8000", "0"),
                              Units = c("mg pip-tazo", "mg", "mg/hr", "mg/hr")), dd)
  expect_identical(r$table$Drug, rep("Zosyn", 4))
  # "pip-tazo" was the product's weight, exactly Zosyn's unit; plain mg was
  # piperacillin, 8/9 of Zosyn's weight, so it is converted at 9/8; and a 0,
  # a stop on either basis, keeps its unit (Devin's review of PR #1041)
  expect_identical(r$table$Units, c("mg", "mg", "mg/hr", "mg/hr"))
  expect_identical(r$table$Dose, c("4500", "4500", "9000", "0"))
  expect_false(r$changed)
  expect_length(r$notes, 1)
  expect_match(r$notes, "converted to Zosyn")
  r1 <- restoredDoseTable(list(Drug = "piperacillin", Time = "0", Dose = "4500",
                               Units = "mg pip-tazo"), dd)
  expect_false(r1$changed)
  expect_length(r1$notes, 0)
  # a dose typed with a thousands separator converts as the grid reads it
  r2 <- restoredDoseTable(list(Drug = "piperacillin", Time = "0", Dose = "4,000", Units = "mg"), dd)
  expect_identical(r2$table$Dose, "4500")
  expect_length(r2$notes, 1)
  # the restored table draws the old curve: the stop still stops
  old <- data.frame(Drug = "piperacillin", Time = c(0, 30), Dose = c(8000, 0),
                    Units = "mg/hr", stringsAsFactors = FALSE)
  restored <- restoredDoseTable(list(Drug = rep("piperacillin", 2), Time = c("0", "30"),
                                     Dose = c("8000", "0"), Units = c("mg/hr", "mg/hr")), dd)$table
  restored$Time <- as.numeric(restored$Time); restored$Dose <- as.numeric(restored$Dose)
  events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  a <- simulateDrugsWithCovariates(old, events, 70, 170, 50, "male", 600, FALSE)[["piperacillin"]]$wide
  b <- simulateDrugsWithCovariates(restored, events, 70, 170, 50, "male", 600, FALSE)[["piperacillin"]]$wide
  expect_equal(b, a)
})

test_that("an R caller's \"mg pip-tazo\" piperacillin rows are dosed as Zosyn", {
  events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  a <- simulateDrugsWithCovariates(data.frame(Drug = "piperacillin", Time = 0, Dose = 4500,
           Units = "mg pip-tazo", stringsAsFactors = FALSE), events, 70, 170, 50, "male", 300, FALSE)
  b <- simulateDrugsWithCovariates(data.frame(Drug = "Zosyn", Time = 0, Dose = 4500,
           Units = "mg", stringsAsFactors = FALSE), events, 70, 170, 50, "male", 300, FALSE)
  expect_equal(a[["piperacillin"]]$wide, b[["piperacillin"]]$wide)
  # factor columns too (CodeRabbit on #1041)
  f <- simulateDrugsWithCovariates(data.frame(Drug = factor("piperacillin"), Time = 0, Dose = 4500,
           Units = factor("mg pip-tazo")), events, 70, 170, 50, "male", 300, FALSE)
  expect_equal(f[["piperacillin"]]$wide, b[["piperacillin"]]$wide)
})

test_that("the Simulation API sends a dose of piperacillin to Zosyn", {
  req <- list(patient = list(weight = 70, height = 170, age = 50, sex = "male"), duration = 60,
              doses = list(drug = "piperacillin", time = 0, dose = 4000, units = "mg"))
  expect_error(apiSimulate(req), "piperacillin is given as Zosyn", class = "stanpumpr_api_error")
  req$doses <- list(drug = "Zosyn", time = 0, dose = 4.5, units = "g")
  expect_no_error(apiSimulate(req))
})

test_that("the label's healthy-subject clearance (not fitted)", {
  # Zosyn label Table 7: CL 210 mL/min = 12.6 L/h after 4 g piperacillin
  cl <- piperacillin(75, 178, 25, "male", adjustToFFM = FALSE, creatinine = 0.9)$PK$default$cl1 * 60
  expect_equal(cl, 12.6, tolerance = 0.15)
})

test_that("the MIC line and the MBC band", {
  mic <- antibioticMic("piperacillin")
  expect_equal(c(mic$MIC, mic$FreeFraction, mic$Threshold), c(8, 0.70, 11.4))
  band <- antibioticMbcBand("piperacillin")
  expect_equal(unname(band$free), c(2, 16, 32))
  expect_equal(unname(band$plotted), c(2.9, 23, 46))
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "piperacillin", ]
  expect_equal(c(row$Lower, row$Typical, row$Upper, row$endCe), c(2.9, 23, 46, 11.4))
})
