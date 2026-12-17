# pantoprazole: see R/drugs_pantoprazole.R (Knebel 2011, Table IV).
noEvents <- data.frame(Time = numeric(0), Event = character(0))

# Table IV and equation 6, written out independently of the model function
knebel <- function(w, age, male = FALSE, pm = FALSE, black = FALSE, preterm = FALSE) {
  a <- max(age, 0.025)
  ag50 <- 0.153 * (if (preterm) 1.38 else 1)
  mat <- a^1.48 / (a^1.48 + ag50^1.48)
  list(v1 = 1.3 * w / 10, v2 = 0.596 * w / 10, v3 = 1,
       cl1 = 1.93 * (w / 10)^0.75 * mat * (if (male) 1.06 else 1) *
         (if (pm) 0.0716 else 1) * (if (black) 1.29 else 1) / 60,
       cl2 = 0.23 * (w / 10)^0.75 / 60, cl3 = 0,
       ka_PO = 1.32 / 60, bioavailability_PO = 1, tlag_PO = 0.444 * 60)
}

test_that("Table IV with the switch off: the published parameters by total weight", {
  actual <- pantoprazole(70, 170, 35, "female", adjustToFFM = FALSE)
  expect_equal(actual$PK$default, knebel(70, 35))
  expect_equal(actual[c("tPeak", "MEAC", "typical", "upperTypical", "lowerTypical")],
               list(tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0))
  expect_match(actual$reference, "Knebel W et al., J Clin Pharmacol 2011;51:333-345", fixed = TRUE)
  expect_match(actual$reference, "https://doi.org/10.1177/0091270010366146", fixed = TRUE)
  # the authors' adult check (p. 341): CL 8.3 L/h and Vss 13.3 L at 70 kg
  expect_equal(actual$PK$default$cl1 * 60, 8.30, tolerance = 0.001)
  expect_equal(actual$PK$default$v1 + actual$PK$default$v2, 13.27, tolerance = 0.001)
  # a 10 kg, 1-year-old girl: the reference weight, nearly mature
  expect_equal(pantoprazole(10, 75, 1, "female", adjustToFFM = FALSE)$PK$default,
               knebel(10, 1))
})

test_that("the source's covariates: sex, CYP2C19 poor, African American, preterm", {
  pk <- function(...) pantoprazole(70, 170, 35, adjustToFFM = FALSE, ...)$PK$default
  ref <- pk(sex = "female")
  expect_equal(pk(sex = "male")$cl1, ref$cl1 * 1.06)
  expect_equal(pk(sex = "female", cyp2c19 = "poor")$cl1, ref$cl1 * 0.0716)
  # only "poor" is separated in the source
  for (ph in c("intermediate", "normal", "rapid", "ultrarapid"))
    expect_identical(pk(sex = "female", cyp2c19 = ph), ref, info = ph)
  expect_equal(pk(sex = "female", race = "black")$cl1, ref$cl1 * 1.29)
  for (r in setdiff(RACE_VALUES, "black"))
    expect_identical(pk(sex = "female", race = r), ref, info = r)
  # the volumes and Q carry none of these
  expect_equal(pk(sex = "male", cyp2c19 = "poor", race = "black")[c("v1", "v2", "cl2")],
               ref[c("v1", "v2", "cl2")])
  expect_error(pantoprazole(70, 170, 35, "male", cyp2c19 = "extensive"), "Invalid cyp2c19")
  expect_error(pantoprazole(70, 170, 35, "male", race = "Caucasian"))

  # preterm (under 38 weeks) multiplies AG50 by 1.38; 38 weeks and blank are term
  infant <- function(ga) pantoprazole(4, 54, 0.1, "female", adjustToFFM = FALSE,
                                      gestationalAge = ga)$PK$default$cl1
  expect_equal(infant(30), knebel(4, 0.1, preterm = TRUE)$cl1)
  expect_equal(infant(38), knebel(4, 0.1)$cl1)
  expect_equal(infant(NULL), knebel(4, 0.1)$cl1)
  expect_lt(infant(30), infant(NULL))
  # an adult is mature whether or not born preterm, to within 0.1%
  adult <- function(ga) pantoprazole(70, 170, 35, "female", adjustToFFM = FALSE,
                                     gestationalAge = ga)$PK$default$cl1
  expect_equal(adult(30), adult(NULL), tolerance = 1e-3)
})

test_that("the maturation floors at the youngest patient studied and is half at 0.153 y", {
  cl <- function(age) pantoprazole(3.5, 50, age, "female", adjustToFFM = FALSE)$PK$default$cl1
  expect_equal(cl(0), cl(0.025))
  expect_gt(cl(0), 0)
  mature <- 1.93 * (3.5 / 10)^0.75 / 60
  expect_equal(cl(0.153) / mature, 0.5)
  expect_equal(cl(1) / mature, 1^1.48 / (1 + 0.153^1.48))
})

test_that("with the switch on, the source's weight terms act at the FFM weight", {
  size <- pkSizeFactors(120, 170, 50, "male", TRUE)
  expect_equal(pantoprazole(120, 170, 50, "male")$PK$default,
               knebel(size$pkWeight, 50, male = TRUE))
  # the reference man's FFM weight is 70 kg
  expect_equal(pantoprazole(70, 170, 35, "male")$PK$default,
               knebel(70, 35, male = TRUE))
})

# A numerical solution of Table IV, written out independently
rk4 <- function(p, dose, route, dur = 0, tend = 24 * 60, h = 0.05) {
  k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
  ka <- p$ka_PO; lag <- p$tlag_PO
  f <- function(A, r) c(-ka * A[1], ka * A[1] - (k10 + k12) * A[2] + k21 * A[3] + r,
                        k12 * A[2] - k21 * A[3])
  tt <- seq(0, tend, by = h)
  A <- c(0, 0, 0)
  cp <- numeric(length(tt))
  for (j in seq_along(tt)) {
    if (route == "PO" && abs(tt[j] - lag) < h / 2) A[1] <- A[1] + dose
    r <- if (route == "IV" && tt[j] < dur - h / 2) dose / dur else 0
    cp[j] <- A[2] / p$v1
    k1 <- f(A, r); k2 <- f(A + h / 2 * k1, r); k3 <- f(A + h / 2 * k2, r); k4 <- f(A + h * k3, r)
    A <- A + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  list(t = tt, cp = cp)
}
auc <- function(t, cp) sum(diff(t) * (head(cp, -1) + tail(cp, -1)) / 2)

test_that("a 40 mg tablet matches a numerical solution and the label's AUC", {
  PK <- getDrugPK("pantoprazole", 70, 170, 35, "female", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "pantoprazole", Time = 0, Dose = 40, Units = "mg PO"),
               noEvents, PK, 24 * 60, FALSE)$wide
  ref <- rk4(knebel(70, 35), 40, "PO")
  expect_lt(max(abs(w$Plasma - approx(ref$t, ref$cp, w$Time)$y)) / max(ref$cp), 1e-3)
  # Protonix tablets: AUC 4.8 mcg.h/mL after 40 mg; this model 4.81 (F = 1)
  expect_equal(auc(ref$t, ref$cp) / 60, 4.81, tolerance = 0.002)
  # the header's peak: 1.84 mcg/mL at 1.3 h
  expect_equal(max(ref$cp), 1.84, tolerance = 0.005)
  expect_equal(ref$t[which.max(ref$cp)] / 60, 1.31, tolerance = 0.01)
  expect_true(all(w$Plasma[w$Time < 0.444 * 60] == 0))
  expect_true(all(is.na(w$`Effect Site`)))
})

test_that("40 mg intravenously over 15 minutes: the header's peak and area", {
  PK <- getDrugPK("pantoprazole", 70, 170, 35, "female", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "pantoprazole", Time = c(0, 15), Dose = c(160, 0),
                          Units = "mg/hr"), noEvents, PK, 24 * 60, FALSE)$wide
  ref <- rk4(knebel(70, 35), 40, "IV", dur = 15)
  expect_lt(max(abs(w$Plasma - approx(ref$t, ref$cp, w$Time)$y)) / max(ref$cp), 2e-3)
  expect_equal(max(w$Plasma), 3.88, tolerance = 0.005)
  expect_equal(auc(ref$t, ref$cp) / 60, 40 / (PK$PK$default$cl1 * 60), tolerance = 0.002)
})

test_that("the label's pediatric 0.8 mg/kg over 15 minutes, entered per kilogram", {
  for (w in c(8, 10)) {
    PK <- getDrugPK("pantoprazole", w, 70, 0.5, "female", adjustToFFM = FALSE)
    perKg <- simCpCe(data.frame(Drug = "pantoprazole", Time = c(0, 15), Dose = c(3.2, 0),
                                Units = "mg/kg/hr"), noEvents, PK, 24 * 60, FALSE)$wide
    fixed <- simCpCe(data.frame(Drug = "pantoprazole", Time = c(0, 15), Dose = c(3.2 * w, 0),
                                Units = "mg/hr"), noEvents, PK, 24 * 60, FALSE)$wide
    expect_equal(perKg$Plasma, fixed$Plasma, info = w)
  }
})

test_that("the half-lives the header records", {
  half <- function(p) {
    k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
    a <- k10 + k12 + k21
    log(2) / (c(a + sqrt(a^2 - 4 * k10 * k21), a - sqrt(a^2 - 4 * k10 * k21)) / 2) / 60
  }
  expect_equal(half(knebel(70, 35)), c(0.658, 3.37), tolerance = 0.003)
  # a poor metaboliser's terminal half-life, against the label's 3.5-10 h
  expect_equal(half(knebel(70, 35, pm = TRUE))[2], 16.5, tolerance = 0.003)
})

test_that("units: intravenous and tablet, a drug of the Other category", {
  d <- getDrugDefaults("pantoprazole")
  expect_equal(d$Units[[1]], c("mg", "mg/kg", "mg/hr", "mg/kg/hr", "mg qd", "mg bid", "mg/kg qd",
                               "mg PO", "mg PO qd", "mg PO bid"))
  expect_equal(d$Category, "Other")
  expect_equal(d$Concentration.Units, "mcg")
})
