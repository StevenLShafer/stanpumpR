# Esketamine (R/drugs_esketamine.R): Perez-Ruixo 2021, three compartments and
# a hepatic compartment, the Spravato nasal spray and noresketamine, on the
# transit-chain engine.  Drafted by Claude Code, 2026-11-30.  Checked three
# ways: Table 3's values with the size switch off; an independent solution of
# the paper's equations (PDF p5) by eigen-decomposition, from Table 3 typed
# here afresh; and the paper's own model-predicted exposures, Table 4.

events <- data.frame(Time = double(), Event = character())

# The paper's equations, per hour, from Table 3; amounts in mg.  States: 1
# nasal depot, 2 gut depot, 3 central, 4 and 5 peripheral, 6 hepatic, 7 and 8
# noresketamine.
perezRuixoMatrix <- function(age = 40, asian = FALSE)
{
  Vc <- 192; Vp1 <- 143; Vp2 <- 417; Q1 <- 84.3; Q2 <- 37.6; Vh <- 101
  Qh <- 151 - 2.19 * (min(max(age, 60), 86) - 60)
  kel <- 1.11 * (if (asian) 0.36 else 1); kmet <- 2.77
  Vcn <- 70; CLn <- 38 * (if (asian) 0.81 else 1); Vpn <- 115; Q3 <- 26.1
  A <- matrix(0, 8, 8)
  A[1, 1] <- -2.93; A[3, 1] <- 2.93
  A[2, 2] <- -1.45; A[6, 2] <- 1.45
  A[3, 3] <- -(Q1 + Q2 + Qh) / Vc
  A[4, 3] <- Q1 / Vc; A[5, 3] <- Q2 / Vc; A[6, 3] <- Qh / Vc
  A[3, 4] <- Q1 / Vp1; A[4, 4] <- -Q1 / Vp1
  A[3, 5] <- Q2 / Vp2; A[5, 5] <- -Q2 / Vp2
  A[3, 6] <- Qh / Vh; A[6, 6] <- -(Qh / Vh + kel + kmet); A[7, 6] <- kmet
  A[7, 7] <- -(CLn + Q3) / Vcn; A[8, 7] <- Q3 / Vcn
  A[7, 8] <- Q3 / Vpn; A[8, 8] <- -Q3 / Vpn
  list(A = A / 60, Vc = Vc, Vcn = Vcn)   # per minute
}

# Concentrations (mcg/mL) of esketamine and noresketamine at `times` (min)
# after the doses (data frame: time, mg, route "IV" or "IN"), stepping
# exactly between every time, device and release end.
perezRuixoAt <- function(times, doses, age = 40, asian = FALSE, japanese = FALSE)
{
  sys <- perezRuixoMatrix(age, asian)
  e <- eigen(sys$A); V <- e$vectors; Vi <- solve(V); lam <- e$values
  FRn <- 0.54 * (if (japanese) 1.34 else 1)
  jumps <- matrix(0, 0, 3); segs <- matrix(0, 0, 3)
  for (k in seq_len(nrow(doses)))
  {
    d <- doses[k, ]
    if (d$route == "IV") { jumps <- rbind(jumps, c(d$time, 3, d$mg)); next }
    nDev <- ceiling(d$mg / 28 - 1e-9)
    amt <- c(rep(28, nDev - 1), d$mg - 28 * (nDev - 1))
    fr <- c(FRn, rep(FRn * 0.62, nDev - 1))
    for (j in seq_len(nDev))
    {
      tj <- d$time + 5 * (j - 1)
      jumps <- rbind(jumps, c(tj, 1, amt[j] * fr[j]))
      segs <- rbind(segs, c(tj, tj + 31.8, amt[j] * (1 - fr[j]) * 0.64 / 31.8))
    }
  }
  cuts <- sort(unique(c(times, jumps[, 1], segs[, 1], segs[, 2])))
  x <- numeric(8); t <- 0
  out <- matrix(NA_real_, length(times), 2)
  for (tc in cuts)
  {
    if (tc > t)
    {
      u <- numeric(8)
      for (g in seq_len(nrow(segs)))
        if (t >= segs[g, 1] - 1e-12 && t < segs[g, 2] - 1e-12) u[2] <- u[2] + segs[g, 3]
      h <- tc - t
      x <- Re(as.vector(V %*% (exp(lam * h) * (Vi %*% x)) +
                          V %*% (((exp(lam * h) - 1) / lam) * (Vi %*% u))))
      t <- tc
    }
    for (j in which(abs(jumps[, 1] - tc) < 1e-9))
      x[jumps[j, 2]] <- x[jumps[j, 2]] + jumps[j, 3]
    w <- which(abs(times - tc) < 1e-9)
    if (length(w)) out[w, ] <- matrix(c(x[3] / sys$Vc, x[7] / sys$Vcn),
                                      length(w), 2, byrow = TRUE)
  }
  out
}

runEsketamine <- function(dose, maximum, age = 40, race = RACE_DEFAULT, ffm = FALSE)
{
  simulateDrugsWithCovariates(dose, events, 70, 170, age, "male", maximum, FALSE,
                              adjustToFFM = ffm, race = race)
}

test_that("Table 3's values with the size switch off", {
  ep <- esketamineParameters(70, 170, 35, "male", adjustToFFM = FALSE)
  expect_equal(ep$pk$v1, 192)
  expect_equal(ep$pk$v2, 143)
  expect_equal(ep$pk$v3, 417)
  expect_equal(ep$pk$cl2 * 60, 84.3)
  expect_equal(ep$pk$cl3 * 60, 37.6)
  expect_equal(ep$hepatic$v, 101)
  expect_equal(ep$hepatic$q * 60, 151)
  expect_equal(ep$hepatic$kel * 60, 1.11)
  expect_equal(ep$hepatic$kMetabolic * 60, 2.77)
  # The well-stirred plasma clearance, Qh CLint / (Qh + CLint), CLint = Vh
  # (kel + kmet) = 391.88 L/h: 109 L/h (the text prints 114 from E rounded)
  clint <- 101 * (1.11 + 2.77)
  expect_equal(ep$pk$cl1 * 60, 151 * clint / (151 + clint))
  expect_equal_rounded(108.99993, ep$pk$cl1 * 60)
  expect_equal(ep$nasal$fraction, 0.54)
  expect_equal(ep$nasal$fractionLater, 0.54 * 0.62)
  expect_equal(ep$nasal$device, 28)
  expect_equal(ep$nasal$interval, 5)
  expect_equal(ep$nasal$ka * 60, 2.93)
  expect_equal(ep$nasal$swallowed$duration, 0.53 * 60)
  expect_equal(ep$nasal$swallowed$ka * 60, 1.45)
  expect_equal(ep$nasal$swallowed$bioavailability, 0.64)
  m <- ep$metabolite
  expect_identical(m$name, "noresketamine")
  expect_equal(m$v, 70)
  expect_equal(m$kel * 60 * m$v, 38)
  expect_equal(m$k12 * 60 * m$v, 26.1)
  expect_equal(m$v * m$k12 / m$k21, 115)
})

test_that("the source's covariates: age on Qh, Asian on kel and CLn/F, Japanese on FRn", {
  q <- function(age) esketamineParameters(70, 170, age, "male", FALSE)$hepatic$q * 60
  expect_equal(q(45), 151)
  expect_equal(q(60), 151)
  expect_equal(q(70), 151 - 21.9)                 # 21.9 L/h per 10 years
  expect_equal(q(86), 151 - 2.19 * 26)
  expect_equal(q(100), q(86))                     # held at the oldest studied
  base <- esketamineParameters(70, 170, 35, "male", FALSE)
  for (race in RACE_ASIAN)
  {
    a <- esketamineParameters(70, 170, 35, "male", FALSE, race = race)
    expect_equal(a$hepatic$kel, base$hepatic$kel * 0.36)
    expect_equal(a$hepatic$kMetabolic, base$hepatic$kMetabolic)
    expect_equal(a$metabolite$kel, base$metabolite$kel * 0.81)
    expect_equal(a$nasal$fraction,
                 0.54 * (if (race == RACE_ASIAN_JAPANESE) 1.34 else 1))
  }
  # Clearance is flow-limited: kel x 0.36 moves it only from 109 to 103 L/h
  a <- esketamineParameters(70, 170, 35, "male", FALSE, race = RACE_ASIAN_OTHER)
  expect_equal(round(a$pk$cl1 * 60), 103)
})

test_that("with the switch on, a 120 kg man is pinned, and E does not move", {
  ep <- esketamineParameters(120, 175, 50, "male", adjustToFFM = TRUE)
  expect_equal_rounded(258.9000226, ep$pk$v1)
  expect_equal_rounded(192.8265794, ep$pk$v2)
  expect_equal_rounded(562.2984867, ep$pk$v3)
  expect_equal_rounded(1.758123865, ep$pk$cl2)
  expect_equal_rounded(0.7841691258, ep$pk$cl3)
  expect_equal_rounded(136.1921994, ep$hepatic$v)
  expect_equal_rounded(3.14918984, ep$hepatic$q)
  expect_equal_rounded(2.273254706, ep$pk$cl1)
  expect_equal_rounded(94.39063326, ep$metabolite$v)
  # Intrinsic clearance scales as a clearance, so the extraction ratio is the
  # reference man's
  extraction <- function(e) {
    clint <- e$hepatic$v * (e$hepatic$kel + e$hepatic$kMetabolic)
    clint / (e$hepatic$q + clint)
  }
  ref <- esketamineParameters(70, 170, 35, "male", adjustToFFM = FALSE)
  expect_equal(extraction(ep), extraction(ref))
  expect_equal_rounded(0.721854, extraction(ref))
})

test_that("the engine is the paper's equations, to rounding", {
  cases <- list(
    list(dose = data.frame(Drug = "esketamine", Time = 0, Dose = 28, Units = "mg"),
         max = 24 * 60),
    list(dose = data.frame(Drug = "esketamine", Time = 0, Dose = 84, Units = "mg IN"),
         max = 24 * 60),
    list(dose = data.frame(Drug = "esketamine", Time = c(0, 3 * 1440),
                           Dose = c(56, 84), Units = "mg IN"), max = 7 * 1440),
    # a partial device beside an intravenous dose
    list(dose = data.frame(Drug = "esketamine", Time = c(0, 30), Dose = c(70, 20),
                           Units = c("mg IN", "mg")), max = 12 * 60)
  )
  for (case in cases)
  {
    sim <- runEsketamine(case$dose, case$max)
    doses <- data.frame(time = case$dose$Time, mg = case$dose$Dose,
                        route = ifelse(grepl("IN", case$dose$Units), "IN", "IV"))
    p <- sim$esketamine$wide
    ref <- perezRuixoAt(p$Time, doses)
    expect_lt(max(abs(p$Plasma - ref[, 1])) / max(ref[, 1]), 1e-10)
    n <- sim$noresketamine$wide
    refN <- perezRuixoAt(n$Time, doses)
    expect_lt(max(abs(n$Plasma - refN[, 2])) / max(refN[, 2]), 1e-10)
  }
})

test_that("Table 4's model-predicted esketamine Cmax and AUC0-24, and noresketamine Cmax", {
  # Table 4 (PDF p12): Cmax (ng/mL) and AUC0-24 (ng.h/mL) after 28, 56 and 84
  # mg, by race and age (the older rows at 70 years).
  table4 <- list(
    list(age = 40, race = RACE_WHITE,
         cmax = c(43.8, 72.5, 101.0), auc = c(147.3, 254.7, 362.2), nor = c(59.1, 119.7, 180.0)),
    list(age = 40, race = RACE_ASIAN_OTHER,
         cmax = c(44.1, 73.2, 102.4), auc = c(158.2, 275.9, 393.5), nor = c(73.4, 148.5, 223.5)),
    list(age = 40, race = RACE_ASIAN_JAPANESE,
         cmax = c(57.5, 94.5, 131.3), auc = c(194.7, 335.1, 475.4), nor = c(72.1, 146.3, 220.4)),
    list(age = 70, race = RACE_WHITE,
         cmax = c(44.6, 73.8, 102.7), auc = c(160.4, 275.8, 391.2), nor = c(57.3, 117.2, 177.0)))
  times <- c(seq(0, 120, by = 0.25), seq(121, 1440, by = 1))
  for (row in table4)
  {
    asian <- raceIsAsian(row$race)
    japanese <- identical(row$race, RACE_ASIAN_JAPANESE)
    for (k in 1:3)
    {
      mg <- 28 * k
      # the engine's own curve: its peak, on its own grid
      sim <- runEsketamine(data.frame(Drug = "esketamine", Time = 0, Dose = mg,
                                      Units = "mg IN"), 1440, row$age, row$race)
      expect_lt(abs(max(sim$esketamine$wide$Plasma) * 1000 / row$cmax[k] - 1), 0.01)
      # the area, from the exact solution on a fine grid
      ref <- perezRuixoAt(times, data.frame(time = 0, mg = mg, route = "IN"),
                          row$age, asian, japanese) * 1000
      auc <- sum(diff(times) * (head(ref[, 1], -1) + tail(ref[, 1], -1)) / 2) / 60
      expect_lt(abs(auc / row$auc[k] - 1), 0.01)
      expect_lt(abs(max(ref[, 2]) / row$nor[k] - 1), 0.01)
    }
  }
  # Table 4's noresketamine AUC0-24 is 29 to 36% below what Table 3 gives,
  # while its Cmax agrees within 0.4%; no ordering of the four noresketamine
  # values reproduces both (see the header of R/drugs_esketamine.R).
})

test_that("the nasal bioavailabilities the text prints: 63, 54, 51 and 50%", {
  ep <- esketamineParameters(70, 170, 35, "male", FALSE)
  clint <- ep$hepatic$v * (ep$hepatic$kel + ep$hepatic$kMetabolic)
  fpo <- 0.64 * ep$hepatic$q / (ep$hepatic$q + clint)
  expect_equal(round(fpo, 3), 0.178)     # Fgut (1 - E) at Table 3's values
  fn <- function(devices) {
    fr <- c(0.54, rep(0.54 * 0.62, devices - 1))
    mean(fr + (1 - fr) * 0.64 * (1 - 0.71))   # with the text's E 0.71
  }
  expect_equal(round(100 * vapply(1:4, fn, numeric(1))), c(63, 54, 51, 50))
})

test_that("the effect site peaks 3 minutes after an intravenous bolus, on the drawn system", {
  for (ffm in c(FALSE, TRUE))
  {
    out <- esketamine(120, 175, 50, "male", adjustToFFM = ffm)
    expect_equal(out$tPeak, 3)
    expect_equal(out$tPeak, ketamine(70, 170, 35, "male")$tPeak)
    p <- out$PK$default
    A <- hepaticDispositionMatrix(p$v1, p$cl2 / p$v1, p$cl2 / p$v2, p$cl3 / p$v1,
                                  p$cl3 / p$v3, out$transitChain$hepatic)
    M <- rbind(cbind(A, 0), c(out$ke0 / p$v1, 0, 0, 0, -out$ke0))
    ce <- function(t) expmScaleSquare(M * t)[5, 1]
    peak <- stats::optimize(ce, c(0.5, 10), maximum = TRUE, tol = 1e-10)$maximum
    expect_equal(peak, 3, tolerance = 1e-6)
  }
  expect_equal_rounded(1.394046713, esketamine(70, 170, 35, "male", FALSE)$ke0)
  expect_equal(c(esketamine(70, 170, 35, "male")$MEAC,
                 esketamine(70, 170, 35, "male")$typical), c(0, 0))
})

test_that("a nasal dose is given device by device, and is still being given while it releases", {
  sim <- simulateDrugsWithCovariates(
    data.frame(Drug = "esketamine", Time = 0, Dose = 84, Units = "mg IN"), events,
    70, 170, 40, "male", 240, TRUE, adjustToFFM = FALSE)
  w <- sim$esketamine$wide
  # each device and each release end is a point of the time line
  expect_true(all(c(0, 5, 10, 31.8, 36.8, 41.8) %in% w$Time))
  # the time until threshold is NA until the last release ends, 41.8 min
  expect_true(all(is.na(w$Recovery[w$Time < 41.8])))
  expect_false(any(is.na(w$Recovery[w$Time >= 41.8])))
  # the depot holds what is still to be absorbed: just after the first
  # device, its nasal share and its bioavailable swallowed share, still to
  # be released, are all there
  dep <- sim$esketamine$compartments
  first <- dep$Depot[dep$Time == 0]
  expect_equal(first, 28 * 0.54 + 28 * 0.46 * 0.64)
})

test_that("noresketamine is formed and drawn, and is not dosed", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "noresketamine", ]
  expect_equal(nrow(row), 1)
  expect_true(is.na(row$Category) || row$Category == "")
  e <- dd[dd$Drug == "esketamine", ]
  expect_identical(e$Category, "Hypnotics and sedatives")
  expect_true("mg IN" %in% trimws(unlist(strsplit(as.character(unlist(e$Units)), ","))))
  # its own function gives the same disposition the parent's chain carries
  n <- noresketamine(70, 170, 35, "male", FALSE)$PK$default
  expect_equal(n$v1, 70)
  expect_equal(n$v2, 115)
  expect_equal(n$cl1 * 60, 38)
  expect_equal(n$cl2 * 60, 26.1)
})

test_that("esketamine is cleared faster than the racemic library ketamine", {
  # The reason it is a drug of its own: Perez-Ruixo's 109 L/h against the
  # racemic model's 62.2 (Ihmsen 2001, from 2026-11-30; Domino 1984's 55
  # before), 1.75-fold, within Ihmsen's own within-subject 26.3 / 14.8.
  e <- getDrugPK("esketamine", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  k <- getDrugPK("ketamine", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_gt(e$cl1 / k$cl1, 1.5)
  # The racemic comparator is Ihmsen's, not Domino's: if it moves again, the
  # numbers in the comment above and in inst/app-help/drugs/esketamine.md do too.
  expect_equal(k$cl1 * 60, 62.16, tolerance = 1e-4)
})

test_that("a Bayesian clearance factor moves the hepatic clearance, not the extraction", {
  X <- esketamine(70, 170, 35, "male", adjustToFFM = FALSE)
  Y <- individualizeModel(X, list(clearance = 1.5, volume = 0.8))
  hx <- X$transitChain$hepatic; hy <- Y$transitChain$hepatic
  wellStirred <- function(h) { ci <- h$v * (h$kel + h$kMetabolic); h$q * ci / (h$q + ci) }
  expect_equal(wellStirred(hy), 1.5 * wellStirred(hx))
  expect_equal(Y$PK$default$cl1, 1.5 * X$PK$default$cl1)
  expect_equal(wellStirred(hy), Y$PK$default$cl1)
  expect_equal(hy$v, 0.8 * hx$v)
  expect_equal(Y$PK$default$v1, 0.8 * X$PK$default$v1)
})

test_that("the physiology sliders and the Visualizer leave esketamine alone, and say so", {
  expect_true(physiologyUnsupported(esketamine(70, 170, 35, "male")))
  entry <- getDrugPK("esketamine", 70, 170, 35, "male")
  expect_match(viewerProblem(entry), "hepatic compartment")
})
