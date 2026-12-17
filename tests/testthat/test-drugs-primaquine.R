# Primaquine (R/drugs_primaquine.R): Chotsiri 2024, Table 2.  Drafted by
# Claude Code, 2026-11-29.  Expectations are computed here from the paper,
# not from the drug file.

ktr <- 6 / 0.563   # /h, five transit compartments and the dose depot

test_that("Chotsiri 2024, Table 2, switch off", {
  for (w in c(44, 62.5, 83, 120)) {
    X <- primaquine(w, 170, 35, "male", adjustToFFM = FALSE)
    set <- X$PK$default
    expect_equal(set$cl1 * 60, 15.4 * (w / 62.5)^0.75)
    expect_equal(set$v1, 163 * w / 62.5)
    expect_equal(set$cl2, 0)
    expect_equal(set$ka_PO * 60, ktr, tolerance = 1e-7)
    expect_equal(set$bioavailability_PO, 1)
    expect_equal(set$tlag_PO, 0)
    expect_identical(X$transitChain$n, 6L)
    expect_equal(X$transitChain$ktr * 60, ktr, tolerance = 1e-7)
    expect_equal(X$transitChain$kMetabolic, 0)
  }
})

test_that("switch on: the weight terms read the pharmacokinetic weight", {
  pkW <- pkSizeFactors(80, 175, 45, "male")$pkWeight
  set <- primaquine(80, 175, 45, "male")$PK$default
  expect_equal(set$v1, 163 * pkW / 62.5)
  expect_equal(set$cl1 * 60, 15.4 * (pkW / 62.5)^0.75)
  w <- primaquine(60, 160, 30, "female")$PK$default
  pkF <- pkSizeFactors(60, 160, 30, "female")$pkWeight
  expect_equal(w$v1, 163 * pkF / 62.5)
})

test_that("half-life against the paper's post hoc median (7.42 h)", {
  set <- primaquine(62.5, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(round(log(2) * set$v1 / set$cl1 / 60, 2), 7.34)
})

test_that("one dose through the engine: the Erlang-chain peak and the simulated area", {
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  dose <- 0.5 * 62.5          # mg base, the paper's largest dose group
  w <- withOutputTimes(seq(0, 600, by = 0.5), simulateDrugsWithCovariates(
    data.frame(Drug = "primaquine", Time = 0, Dose = 0.5, Units = "mg/kg PO",
               stringsAsFactors = FALSE),
    ev, 62.5, 170, 35, "male", 72 * 60, FALSE, adjustToFFM = FALSE))$primaquine$wide
  # An independent solution: an Erlang(6, ktr) input into one compartment,
  # in ng/mL.
  ke <- 15.4 / 163
  h <- seq(0, 12, by = 1 / 120)
  erlang <- function(t) dgamma(t, shape = 6, rate = ktr)
  ref <- sapply(h, function(t) if (t == 0) 0 else
    integrate(function(s) erlang(s) * exp(-ke * (t - s)), 0, t)$value) * dose / 163 * 1000
  got <- approx(w$Time / 60, w$Plasma, h)$y
  expect_lt(max(abs(got - ref)), 1e-4 * max(ref))
  expect_equal(round(h[which.max(ref)], 2), 1.19)
  # The simulated area to infinity is dose / CL (Table 3's AUC24 of 130 is a
  # misprint): the trapezoid to 72 h plus the tail C(72 h) / ke.
  cl <- primaquine(62.5, 170, 35, "male", adjustToFFM = FALSE)$PK$default$cl1 * 60   # L/h
  hh <- w$Time / 60
  auc <- sum(diff(hh) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) +
    tail(w$Plasma, 1) / ke
  expect_equal(auc, dose / cl * 1000, tolerance = 1e-3)
  expect_equal(round(dose / cl * 1000), 2029)
})

test_that("the label's dose basis is base, with no conversion", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "primaquine", ]
  expect_identical(row$Concentration.Units, "ng")
  expect_true(all(c("mg PO", "mg PO qd", "mg/kg PO", "mg/kg PO qd") %in%
                    unlist(row$Units)))
})
