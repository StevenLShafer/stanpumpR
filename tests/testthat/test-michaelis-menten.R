# The numerical Michaelis-Menten engine, R/advanceMichaelisMenten.R.
# Drafted by Claude Code, 2026-10-10, at the request of Steven L. Shafer.

mmPK <- function(v = 50, vmax = 0.5, km = 5, ka = 0.01, F = 1, tlag = 0,
                 kConversion = NULL, ka_IM = NULL, saltFactor = list(),
                 oralFormulations = NULL, k23 = NULL, k32 = NULL)
{
  list(
    PK = list(default = list(v1 = v, ka_PO = ka, bioavailability_PO = F,
                             tlag_PO = tlag)),
    oralFormulations = oralFormulations,
    michaelisMenten = list(vmax = vmax, km = km, kConversion = kConversion,
                           ka_IM = ka_IM, saltFactor = saltFactor,
                           k23 = k23, k32 = k32)
  )
}

mmDose <- function(Time, Dose, Units)
{
  route <- doseRoute(Units)
  rate <- isRateUnit(Units)
  data.frame(Time = Time, Dose = Dose, Units = Units,
             Bolus = route == ROUTE_IV & !rate, PO = route == ROUTE_PO & !rate,
             IM = route == ROUTE_IM & !rate, stringsAsFactors = FALSE)
}

test_that("with Km far above the concentrations it is the linear one-compartment model", {
  # CL = Vmax / Km when C << Km
  V <- 40; CL <- 0.05; km <- 1e7
  PK <- mmPK(v = V, vmax = CL * km, km = km, ka = 0.02, F = 0.8)
  dose <- mmDose(c(0, 300, 600), c(100, 50, 0.5), c("mg", "mg PO", "mg/min"))
  out <- advanceMichaelisMenten(dose, PK, 1440)
  k <- CL / V; ka <- 0.02
  exact <- function(t) {
    iv <- 100 / V * exp(-k * t)
    po <- ifelse(t >= 300, 0.8 * 50 * ka / (V * (ka - k)) *
                   (exp(-k * (t - 300)) - exp(-ka * (t - 300))), 0)
    inf <- ifelse(t >= 600, 0.5 / CL * (1 - exp(-k * (t - 600))), 0)
    iv + po + inf
  }
  expect_equal(out$Cp, exact(out$Time), tolerance = 1e-6)
  expect_true(all(is.na(out$Ce)))
  expect_true(all(is.na(out$Recovery)))
})

test_that("an intravenous bolus follows the implicit analytical solution", {
  # t = (C0 - C) V / Vmax + Km V / Vmax ln(C0 / C)
  V <- 50; vmax <- 0.35; km <- 5
  PK <- mmPK(v = V, vmax = vmax, km = km)
  out <- advanceMichaelisMenten(mmDose(0, 1000, "mg"), PK, 7 * 1440)
  C0 <- 1000 / V
  keep <- out$Cp > 0.05
  tExact <- (C0 - out$Cp[keep]) * V / vmax + km * V / vmax * log(C0 / out$Cp[keep])
  expect_equal(out$Time[keep], tExact, tolerance = 1e-5)
})

test_that("a constant infusion approaches Css = Km R / (Vmax - R)", {
  V <- 50; vmax <- 0.35; km <- 5; R <- 0.25
  PK <- mmPK(v = V, vmax = vmax, km = km)
  out <- advanceMichaelisMenten(mmDose(0, R, "mg/min"), PK, 60 * 1440)
  expect_equal(tail(out$Cp, 1), km * R / (vmax - R), tolerance = 1e-4)
  # disproportionate: 20% more rate gives far more than 20% more concentration
  out2 <- advanceMichaelisMenten(mmDose(0, 1.2 * R, "mg/min"), PK, 60 * 1440)
  expect_gt(tail(out2$Cp, 1) / tail(out$Cp, 1), 2)
})

test_that("a prodrug in equivalents converts first order and keeps its mass", {
  V <- 50; km <- 1e7; CL <- 1e-12
  kc <- log(2) / 15
  PK <- mmPK(v = V, vmax = CL * km, km = km, kConversion = kc, ka_IM = 0.03,
             saltFactor = list(PE = 0.92, IV = 0.92))
  out <- advanceMichaelisMenten(mmDose(0, 1000, "mg PE"), PK, 600)
  # no elimination: central amount = 0.92 x 1000 x (1 - exp(-kc t))
  expect_equal(out$Cp * V, 920 * (1 - exp(-kc * out$Time)), tolerance = 1e-6)
  im <- advanceMichaelisMenten(mmDose(0, 1000, "mg PE IM"), PK, 2000)
  expect_equal(tail(im$Cp, 1) * V, 920, tolerance = 1e-4)
  inf <- advanceMichaelisMenten(mmDose(c(0, 10), c(100, 0), c("mg PE/min", "mg PE/min")),
                                PK, 2000)
  expect_equal(tail(inf$Cp, 1) * V, 920, tolerance = 1e-4)
})

test_that("each oral formulation has its own depot, salt factor and absorption", {
  V <- 50; km <- 1e7; CL <- 1e-12
  PK <- mmPK(v = V, vmax = CL * km, km = km, ka = 0.02, F = 0.9,
             saltFactor = list(default = 0.92, liquid = 1),
             oralFormulations = list(liquid = list(default = list(
               ka_PO = 0.05, bioavailability_PO = 1, tlag_PO = 0))))
  out <- advanceMichaelisMenten(mmDose(c(0, 0), c(100, 100), c("mg PO", "mg PO liquid")),
                                PK, 3000)
  expect_equal(tail(out$Cp, 1) * V, 100 * 0.9 * 0.92 + 100, tolerance = 1e-4)
  t <- out$Time
  expect_equal(out$Cp * V,
               82.8 * (1 - exp(-0.02 * t)) + 100 * (1 - exp(-0.05 * t)),
               tolerance = 1e-6)
})

test_that("units it cannot represent are refused", {
  PK <- mmPK()
  expect_error(advanceMichaelisMenten(mmDose(0, 10, "mg IN"), PK, 100), "cannot simulate")
})

# The extensions for exenatide (R/drugs_exenatide.R): a parallel linear
# clearance, a peripheral compartment, and the sequential zero-order then
# saturable subcutaneous absorption.
scPK <- function(v1 = 5, v2 = 7, cl2 = 0, clLinear = 0.08, vmax = 1e-9,
                 km = 1e9, fr = 0.6, tau = 80, kaMax = 200, kmKa = 2e4, F = 1)
{
  list(
    PK = list(default = list(v1 = v1, v2 = v2, cl2 = cl2)),
    michaelisMenten = list(
      vmax = vmax, km = km, clLinear = clLinear,
      saturableSC = list(fraction = fr, duration = tau, kaMax = kaMax,
                         kmKa = kmKa, bioavailability = F)
    )
  )
}
scDose <- function(Time, Dose, Units)
{
  d <- mmDose(Time, Dose, Units)
  d$RA <- doseRoute(Units) == ROUTE_SC
  d
}

test_that("with kmKa and Km far above the amounts, SC is a box then a Bateman curve", {
  V <- 5; CL <- 0.08; k <- CL / V
  fr <- 0.6; tau <- 80; D <- 10000
  kmKa <- 1e12; kaMax <- 0.01 * kmKa / fr     # ka = F fr kaMax / kmKa = 0.01
  ka <- 0.01
  PK <- scPK(v1 = V, clLinear = CL, fr = fr, tau = tau, kaMax = kaMax, kmKa = kmKa)
  out <- advanceMichaelisMenten(scDose(0, D, "mcg SC"), PK, 1440)
  R <- D * (1 - fr) / tau
  box <- function(t) ifelse(t <= tau, R / CL * (1 - exp(-k * t)),
                            R / CL * (1 - exp(-k * tau)) * exp(-k * (t - tau)))
  depot <- function(t) ifelse(t >= tau, fr * D * ka / (V * (ka - k)) *
                                (exp(-k * (t - tau)) - exp(-ka * (t - tau))), 0)
  expect_equal(out$Cp, box(out$Time) + depot(out$Time), tolerance = 1e-6)
})

test_that("the peripheral compartment is the linear two-compartment model", {
  v1 <- 5; v2 <- 7; CL <- 0.08; Q <- 0.06
  PK <- scPK(v1 = v1, v2 = v2, cl2 = Q, clLinear = CL)
  out <- advanceMichaelisMenten(scDose(0, 1000, "mg"), PK, 1440)
  k10 <- CL / v1; k12 <- Q / v1; k21 <- Q / v2
  b <- k10 + k12 + k21
  l <- c(b + sqrt(b^2 - 4 * k10 * k21), b - sqrt(b^2 - 4 * k10 * k21)) / 2
  A <- c((k21 - l[1]) / (l[2] - l[1]), (k21 - l[2]) / (l[1] - l[2])) / v1
  exact <- 1000 * (A[1] * exp(-l[1] * out$Time) + A[2] * exp(-l[2] * out$Time))
  expect_equal(out$Cp, exact, tolerance = 1e-6)
})

test_that("without elimination every SC dose reaches the body in full", {
  PK <- scPK(v1 = 5, v2 = 7, cl2 = 0.06, clLinear = 0, kmKa = 16900, kaMax = 213)
  out <- advanceMichaelisMenten(scDose(c(0, 720), c(10000, 5000), c("mcg SC", "mcg SC")),
                                PK, 14 * 1440)
  # at equilibrium the two compartments share one concentration
  expect_equal(tail(out$Cp, 1) * (5 + 7), 15000, tolerance = 1e-6)
})

test_that("an SC rate, or SC without the block, is refused", {
  PK <- scPK()
  expect_error(advanceMichaelisMenten(scDose(0, 1, "mcg/hr SC"), PK, 600),
               "cannot simulate")
  expect_error(advanceMichaelisMenten(scDose(0, 1, "mcg SC"), mmPK(), 600),
               "cannot simulate")
  bad <- scPK(); bad$michaelisMenten$saturableSC$duration <- 0
  expect_error(validateMichaelisMenten(bad$michaelisMenten, "x"), "saturableSC")
  bad <- scPK(); bad$michaelisMenten$clLinear <- -1
  expect_error(validateMichaelisMenten(bad$michaelisMenten, "x"), "clLinear")
})

# Target binding (R/drugs_linagliptin.R, R/drugs_vildagliptin.R) and the
# oral transit compartment.
bindPK <- function(v1 = 10, v2 = 30, cl2 = 0.5, clLinear = 0.2, ka = 0.02,
                   rapid = NULL, target = NULL, kaTransit = NULL)
{
  list(
    PK = list(default = list(v1 = v1, v2 = v2, cl2 = cl2, ka_PO = ka,
                             bioavailability_PO = 1, tlag_PO = 0)),
    michaelisMenten = list(vmax = 0, km = 1, clLinear = clLinear,
                           rapidBinding = rapid, targetBinding = target,
                           kaTransit = kaTransit)
  )
}

test_that("the unbound concentration solves the binding equilibrium", {
  for (total in c(1e-9, 1e-3, 0.5, 5, 500)) {
    cu <- unboundAtEquilibrium(total, B = 4.97, kd = 0.0652)
    expect_equal(cu + 4.97 * cu / (0.0652 + cu), total, tolerance = 1e-12)
  }
  expect_equal(unboundAtEquilibrium(0, 1, 1), 0)
  expect_equal(unboundAtEquilibrium(2, 0, 1), 2)
})

test_that("rapid binding with no capacity is the unbound two-compartment model", {
  plain <- advanceMichaelisMenten(mmDose(0, 100, "mg PO"), bindPK(), 2000)
  none <- advanceMichaelisMenten(mmDose(0, 100, "mg PO"),
                                 bindPK(rapid = list(bmaxCentral = 0, amaxPeripheral = 0,
                                                     kd = 1)), 2000)
  expect_equal(none$Cp, plain$Cp, tolerance = 1e-12)
})

test_that("rapid binding keeps the mass and ends at one unbound concentration", {
  rb <- list(bmaxCentral = 2, amaxPeripheral = 50, kd = 0.1)
  PK <- bindPK(clLinear = 1e-12, rapid = rb)
  out <- advanceMichaelisMenten(mmDose(0, 100, "mg"), PK, 20000)
  total <- tail(out$Cp, 1)                     # plotted: total, central
  cu <- unboundAtEquilibrium(total, 2, 0.1)
  # the peripheral compartment holds the same unbound concentration
  amountP <- 30 * cu + 50 * cu / (0.1 + cu)
  expect_equal(total * 10 + amountP, 100, tolerance = 1e-6)
  # binding: the clearance of the total is far below the unbound clearance
  bound <- advanceMichaelisMenten(mmDose(0, 1, "mg"), bindPK(rapid = rb), 600)
  free <- advanceMichaelisMenten(mmDose(0, 1, "mg"), bindPK(), 600)
  expect_gt(tail(bound$Cp, 1), 10 * tail(free$Cp, 1))
})

test_that("target binding keeps the mass and reaches the binding steady state", {
  tb <- list(rmaxCentral = 1, rmaxPeripheral = 40, kd = 2, k2 = 0.4,
             koff = 0.01, kdeg = 0)
  PK <- bindPK(clLinear = 1e-12, target = tb)
  out <- advanceMichaelisMenten(mmDose(0, 100, "mg"), PK, 30000)
  c <- tail(out$Cp, 1)                         # plotted: free, central
  a <- tb$k2 * c / (tb$kd + c)
  complex <- (tb$rmaxCentral + tb$rmaxPeripheral) * a / (a + tb$koff)
  expect_equal(c * (10 + 30) + complex, 100, tolerance = 1e-6)
  # hydrolysis by the target is a second way out
  gone <- advanceMichaelisMenten(mmDose(0, 100, "mg"),
                                 bindPK(clLinear = 1e-12,
                                        target = modifyList(tb, list(kdeg = 0.01))),
                                 30000)
  expect_lt(tail(gone$Cp, 1), 0.01 * c)
})

test_that("a transit compartment puts a second first-order step before the depot", {
  V <- 10; CL <- 0.1; k <- CL / V; a <- 0.03; b <- 0.02
  PK <- bindPK(cl2 = 0, clLinear = CL, ka = b, kaTransit = a)
  out <- advanceMichaelisMenten(mmDose(0, 100, "mg PO"), PK, 1440)
  t <- out$Time
  exact <- 100 * a * b * (exp(-a * t) / ((b - a) * (k - a)) +
                            exp(-b * t) / ((a - b) * (k - b)) +
                            exp(-k * t) / ((a - k) * (b - k))) / V
  expect_equal(out$Cp, exact, tolerance = 1e-6)
})

test_that("binding blocks are validated", {
  mm <- bindPK()$michaelisMenten
  expect_error(validateMichaelisMenten(modifyList(mm, list(clLinear = 0)), "x"), "vmax")
  expect_error(validateMichaelisMenten(
    modifyList(mm, list(rapidBinding = list(bmaxCentral = 1, amaxPeripheral = 1, kd = 0))),
    "x"), "rapidBinding")
  expect_error(validateMichaelisMenten(
    modifyList(mm, list(targetBinding = list(rmaxCentral = 1, rmaxPeripheral = 1, kd = 1,
                                             k2 = 0, koff = 0, kdeg = 0))),
    "x"), "targetBinding")
  expect_error(validateMichaelisMenten(
    modifyList(mm, list(rapidBinding = list(bmaxCentral = 1, amaxPeripheral = 1, kd = 1),
                        targetBinding = list(rmaxCentral = 1, rmaxPeripheral = 1, kd = 1,
                                             k2 = 1, koff = 0, kdeg = 0))),
    "x"), "alternatives")
  expect_error(validateMichaelisMenten(modifyList(mm, list(kaTransit = -1)), "x"),
               "kaTransit")
})

# -----------------------------------------------------------------------------
# The optional peripheral compartment (k23/k32), added for GHB.  Every drug
# that declares neither must be unchanged, which the tests above still pin;
# these check that the new states are right when a drug does declare them.
# Claude Code, 2026-10-17, at the request of Steven L. Shafer.
# -----------------------------------------------------------------------------

test_that("declaring neither rate constant leaves the peripheral compartment empty", {
  # The same model with and without the fields present but NULL: identical.
  V <- 40; CL <- 0.05; km <- 1e7
  dose <- mmDose(c(0, 300), c(100, 50), c("mg", "mg PO"))
  bare <- advanceMichaelisMenten(dose, mmPK(v = V, vmax = CL * km, km = km), 900)
  nulls <- advanceMichaelisMenten(
    dose, mmPK(v = V, vmax = CL * km, km = km, k23 = NULL, k32 = NULL), 900)
  expect_identical(bare$Cp, nulls$Cp)
})

test_that("with Km far above the concentrations it is the linear TWO-compartment model", {
  # The exact bi-exponential solution of an intravenous bolus, written here
  # from the micro constants rather than taken from the engine.
  V <- 30; CL <- 1.2; km <- 1e9; k12 <- 0.0016; k21 <- 0.0089; D <- 2000
  k10 <- CL / V
  s <- k10 + k12 + k21
  alpha <- (s + sqrt(s^2 - 4 * k10 * k21)) / 2
  beta  <- (s - sqrt(s^2 - 4 * k10 * k21)) / 2
  exact <- function(t) D / V * ((k21 - alpha) / (beta - alpha) * exp(-alpha * t) +
                                (k21 - beta) / (alpha - beta) * exp(-beta * t))

  r <- advanceMichaelisMenten(mmDose(0, D, "mg"),
                              mmPK(v = V, vmax = CL * km, km = km,
                                   k23 = k12, k32 = k21), 600)
  keep <- r$Time > 0
  expect_equal(r$Cp[keep], exact(r$Time[keep]), tolerance = 1e-4)
  # And it is genuinely two-compartment: dropping the peripheral compartment
  # changes the curve, most visibly late, when drug returns from it.
  one <- advanceMichaelisMenten(mmDose(0, D, "mg"),
                                mmPK(v = V, vmax = CL * km, km = km), 600)
  late <- r$Time > 120
  expect_gt(max(abs(one$Cp[late] - r$Cp[late]) / r$Cp[late]), 0.2)
})

test_that("the peripheral compartment conserves mass and equilibrates at k23/k32", {
  # With no elimination at all, the whole dose must end up distributed in the
  # ratio the rate constants set, and none of it may vanish.
  V <- 25; k23 <- 0.01; k32 <- 0.04; D <- 500
  r <- advanceMichaelisMenten(mmDose(0, D, "mg"),
                              mmPK(v = V, vmax = 1e-12, km = 1e6,
                                   k23 = k23, k32 = k32), 3000)
  central <- r$Cp[nrow(r)] * V
  # Ap/Ac -> k23/k32 at equilibrium, so Ac -> D * k32 / (k23 + k32)
  expect_equal(central, D * k32 / (k23 + k32), tolerance = 1e-3)
})

test_that("a peripheral compartment needs both rate constants, both positive", {
  expect_error(validateMichaelisMenten(list(vmax = 1, km = 1, k23 = 0.01), "x"),
               "needs both k23 and k32")
  expect_error(validateMichaelisMenten(list(vmax = 1, km = 1, k32 = 0.01), "x"),
               "needs both k23 and k32")
  expect_error(
    validateMichaelisMenten(list(vmax = 1, km = 1, k23 = 0, k32 = 0.01), "x"),
    "k23 must be positive")
  expect_error(
    validateMichaelisMenten(list(vmax = 1, km = 1, k23 = 0.01, k32 = -1), "x"),
    "k32 must be positive")
  expect_silent(
    validateMichaelisMenten(list(vmax = 1, km = 1, k23 = 0.01, k32 = 0.04), "x"))
})

# -----------------------------------------------------------------------------
# Saturable distribution to an amount compartment (paclitaxel, Joerger 2006)
# and the unbound plotted concentration under rapid binding (vincristine in
# children, Nijstad 2022).  Claude Code, 2026-11-06, at the request of Steven
# L. Shafer.
# -----------------------------------------------------------------------------

sdPK <- function(v1 = 12, v2 = 250, cl2 = 0.3, vmax = 0.6, km = 0.5,
                 sd = list(vmax = 2.4, km = 0.7, k21 = 0.02))
  list(
    PK = list(default = list(v1 = v1, v2 = v2, cl2 = cl2)),
    michaelisMenten = list(vmax = vmax, km = km, saturableDistribution = sd)
  )

test_that("with both Km far above the concentrations it is the linear three-compartment model", {
  # Below its Km the saturable transfer is first order at vmax / (km V1),
  # and the system is linear: x(t) = exp(A t) x(0), from the eigenvectors.
  V1 <- 12; V2 <- 250; Q <- 0.3; CL <- 0.06; k13 <- 0.15; k31 <- 0.02; big <- 1e7
  PK <- sdPK(v1 = V1, v2 = V2, cl2 = Q, vmax = CL * big, km = big,
             sd = list(vmax = k13 * V1 * big, km = big, k21 = k31))
  out <- advanceMichaelisMenten(mmDose(0, 100, "mg"), PK, 1440)
  A <- matrix(c(-(CL + Q) / V1 - k13, Q / V1, k13,
                Q / V2, -Q / V2, 0,
                k31, 0, -k31), 3, 3)
  e <- eigen(A)
  coef <- solve(e$vectors, c(100, 0, 0))
  exact <- vapply(out$Time, function(t)
    Re(sum(e$vectors[1, ] * coef * exp(e$values * t))) / V1, numeric(1))
  # the fastest rate here, 0.18 /min, leaves the 2-min Runge-Kutta step 3e-6 off
  expect_equal(out$Cp, exact, tolerance = 1e-5)
  # the linear peripheral compartment is still reported (the amount one has no volume)
  expect_true(any(out$C2 > 0))
})

test_that("saturable distribution keeps the mass and equilibrates", {
  sd <- list(vmax = 2.4, km = 0.7, k21 = 0.02)
  PK <- sdPK(vmax = 1e-12, km = 1e6, sd = sd)
  out <- advanceMichaelisMenten(mmDose(0, 100, "mg"), PK, 40000)
  C <- tail(out$Cp, 1)
  # at equilibrium the amount compartment holds vmax C / ((km + C) k21)
  held <- sd$vmax * C / ((sd$km + C) * sd$k21)
  expect_equal(C * 12 + tail(out$C2, 1) * 250 + held, 100, tolerance = 1e-6)
  expect_equal(tail(out$C2, 1), C, tolerance = 1e-6)
  # saturation: a tenfold dose is held proportionally less in the amount compartment
  small <- advanceMichaelisMenten(mmDose(0, 10, "mg"), PK, 40000)
  expect_gt(tail(out$Cp, 1), 10 * tail(small$Cp, 1))
})

test_that("rapid binding can plot the unbound central concentration", {
  rb <- list(bmaxCentral = 2, amaxPeripheral = 0, kd = 0.1)
  total <- advanceMichaelisMenten(mmDose(0, 50, "mg"), bindPK(rapid = rb), 1440)
  unbound <- advanceMichaelisMenten(mmDose(0, 50, "mg"),
                                    bindPK(rapid = modifyList(rb, list(plotted = "unbound"))),
                                    1440)
  # the same simulation, plotted at the binding equilibrium of its total
  expect_equal(unbound$Cp,
               vapply(total$Cp, unboundAtEquilibrium, numeric(1), B = 2, kd = 0.1),
               tolerance = 1e-12)
  expect_equal(unbound$C2, total$C2)
  # "total" is the default, as linagliptin has it
  explicit <- advanceMichaelisMenten(mmDose(0, 50, "mg"),
                                     bindPK(rapid = modifyList(rb, list(plotted = "total"))),
                                     1440)
  expect_identical(explicit$Cp, total$Cp)
})

test_that("the new blocks are validated", {
  mm <- sdPK()$michaelisMenten
  expect_identical(validateMichaelisMenten(mm, "x"), mm)
  expect_error(validateMichaelisMenten(
    modifyList(mm, list(saturableDistribution = list(vmax = 1, km = 1, k21 = 0))), "x"),
    "saturableDistribution")
  noReturn <- mm
  noReturn$saturableDistribution <- list(vmax = 1, km = 1)   # (modifyList would merge)
  expect_error(validateMichaelisMenten(noReturn, "x"), "saturableDistribution")
  rb <- bindPK()$michaelisMenten
  expect_error(validateMichaelisMenten(
    modifyList(rb, list(rapidBinding = list(bmaxCentral = 1, amaxPeripheral = 0, kd = 1,
                                            plotted = "free"))), "x"),
    "plotted")
})

test_that("the adaptive step is exact where the answer is known, and agrees for phenytoin", {
  # mmDormandPrince() on exponential decay, two states at different rates
  f <- function(t, x) c(-0.01, -0.2) * x
  out <- mmDormandPrince(f, c(100, 5), 0, 500, 2, 1e-9, 1e-9)
  expect_equal(out$x, c(100, 5) * exp(-c(0.01, 0.2) * 500), tolerance = 1e-8)
  # Phenytoin takes it (its michaelisMenten block's adaptiveStep): the
  # curve is the fixed 2-minute step's within MM_ADAPTIVE_RTOL's reach,
  # measured to 5e-7 of the peak across eleven regimens against a 0.25-minute
  # step (2026-11-14), where the user's bound is 1%
  ET0 <- data.frame(Time = numeric(0), Event = character(0))
  for (units in c("mg PO ER tid", "mg PE IM")) {
    DT <- data.frame(Drug = "phenytoin", Time = 0, Dose = 100, Units = units,
                     stringsAsFactors = FALSE)
    drugs <- recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = 50, weight = 70,
                           height = 170, sex = "male")
    expect_true(drugs$phenytoin$michaelisMenten$adaptiveStep)
    adaptive <- processdoseTable(DT, ET0, drugs, 7 * 1440, FALSE)$phenytoin$wide
    drugs$phenytoin$michaelisMenten$adaptiveStep <- FALSE
    fixed <- processdoseTable(DT, ET0, drugs, 7 * 1440, FALSE)$phenytoin$wide
    expect_identical(adaptive$Time, fixed$Time)
    expect_lt(max(abs(adaptive$Plasma - fixed$Plasma)) / max(fixed$Plasma), 1e-5)
  }
})
