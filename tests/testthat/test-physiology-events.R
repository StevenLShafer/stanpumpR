# Physiology events (R/physiologyEvents.R): the physiology panel recorded at
# a time, physiology normal from 0 and each event's from its time, the
# amounts in the compartments carried across each step (convertState()).

# A matrix exponential of the test's own (scaling and squaring of a Taylor
# series), so the reference needs no package: Matrix is not installed on every
# CI runner, and the engine's own exponentials are not used
referenceExpm <- function(A)
{
  s <- max(0L, as.integer(ceiling(log2(max(1, norm(A, "1")))) + 1L))
  B <- A / 2^s
  E <- diag(nrow(A))
  term <- E
  for (k in 1:30) {
    term <- term %*% B / k
    E <- E + term
  }
  for (i in seq_len(s)) E <- E %*% E
  E
}

# An independent reference: the compartment amounts and the effect site
# advanced by one augmented matrix exponential per piece, the amounts carried
# across every switch of parameters, a bolus added to the central amount.
physiologyEventReference <- function(pieces, boluses, t)
{
  K <- function(p, rate) {
    M <- matrix(0, 5, 5)
    M[1, 1:3] <- c(-(p$k10 + p$k12 + p$k13), p$k21, p$k31)
    M[2, 1:2] <- c(p$k12, -p$k21)
    M[3, c(1, 3)] <- c(p$k13, -p$k31)
    M[4, 1] <- p$ke0 / p$v1
    M[4, 4] <- -p$ke0
    M[1, 5] <- rate
    M
  }
  x <- c(0, 0, 0, 0, 1)
  last <- pieces[[1]]
  for (pc in pieces) {
    if (t <= pc$from) break
    x[1] <- x[1] + sum(boluses$amount[boluses$time == pc$from])
    dt <- min(t, pc$to) - pc$from
    x <- as.vector(referenceExpm(K(pc$pk, pc$rate) * dt) %*% x)
    last <- pc
  }
  c(Cp = x[1] / last$pk$v1, Ce = x[4])
}

test_that("a physiology event's settings survive the event table and refuse what is out of range", {
  x <- physiologyEventNormal()
  x[["cardiac"]] <- 0.5
  x[["temperature"]] <- 33.5
  x[["altitude"]] <- 2400
  x[["endobronchial"]] <- 1
  s <- physiologyEventEncode(x)
  expect_equal(physiologyEventDecode(s), checkPhysiologyEvent(x))
  expect_null(physiologyEventDecode("liver=1;liver=2"))
  expect_null(physiologyEventDecode("cardiac=50"))
  expect_null(physiologyEventDecode("altitude=-1"))
  expect_null(physiologyEventDecode("endobronchial=0.5"))
  expect_null(physiologyEventDecode("nonsense"))
  expect_null(physiologyEventDecode(strrep("a", 1000)))
  expect_null(physiologyEventDecode(c("liver=1", "liver=1")))
  expect_null(physiologyEventDecode(NA_character_))
  # A missing field is normal
  expect_equal(physiologyEventDecode("cardiac=0.5")[["liver"]], 1)
  expect_match(physiologyEventSummary(x), "Cardiac output x0.5")
  expect_match(physiologyEventSummary(x), "Endobronchial intubation")
  expect_false(grepl("Altitude", physiologyEventSummary(x, gas = FALSE)))
})

test_that("physiologyEventsFrom() reads only readable Physiology rows, in time order, the last of a tie", {
  a <- physiologyEventNormal(); a[["liver"]] <- 0.5
  b <- physiologyEventNormal(); b[["liver"]] <- 2
  ET <- data.frame(Time = c(90, 30, 30, 10, 20),
                   Event = c("Physiology", "Physiology", "Physiology", "CPB Start", "Physiology"),
                   Settings = c(physiologyEventEncode(a), physiologyEventEncode(a),
                                physiologyEventEncode(b), "", "liver=999"))
  pe <- physiologyEventsFrom(ET)
  expect_equal(pe$Time, c(30, 90))
  expect_equal(pe$liver, c(2, 0.5))
  expect_equal(nrow(physiologyEventsFrom(ET[, c("Time", "Event")])), 0)
  expect_equal(nrow(physiologyEventsFrom(NULL)), 0)
})

test_that("the clinical and physiology events interleave on one time line", {
  tl <- physiologyEventTimeline(
    data.frame(Time = c(30, 70), Event = c("CPBStart", "CPBEnd")),
    data.frame(Time = c(50, 70), State = 1:2))
  expect_equal(tl$Time, c(0, 30, 50, 70))
  expect_equal(tl$Event, c("default", "CPBStart", "CPBStart@physiology1",
                           "CPBEnd@physiology2"))
})

test_that("propofol steps to an event's physiology with the amounts carried across (matrix exponential)", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "propofol", ]
  s <- physiologyEventNormal()
  s[["cardiac"]] <- 0.5
  s[["liver"]] <- 0.3
  ET <- data.frame(Time = 40, Event = "Physiology", Settings = physiologyEventEncode(s))
  build <- function(p) getDrugPK("propofol", 70, 170, 50, "male", row, physiology = p)
  PK <- physiologyEventPK(build, physiologyEventsFrom(ET))
  expect_equal(names(PK$PK), c("default", "default@physiology1"))
  p0 <- PK$PK[["default"]]
  p1 <- PK$PK[["default@physiology1"]]
  # Normal physiology before the event: the set built with no physiology
  expect_equal(p0$v1, getDrugPK("propofol", 70, 170, 50, "male", row)$PK[[1]]$v1)
  expect_false(isTRUE(all.equal(p0$v1, p1$v1)))
  expect_false(isTRUE(all.equal(p0$ke0, p1$ke0)))

  DT <- data.frame(Drug = "propofol", Time = c(0, 0, 60, 90), Dose = c(2, 100, 1, 0),
                   Units = c("mg/kg", "mcg/kg/min", "mg/kg", "mcg/kg/min"))
  sim <- simCpCe(DT, ET, PK, maximum = 180, plotRecovery = FALSE)
  w <- sim$wide
  r <- 100 * 70 / 1000
  pieces <- list(list(from = 0, to = 40, pk = p0, rate = r),
                 list(from = 40, to = 60, pk = p1, rate = r),
                 list(from = 60, to = 90, pk = p1, rate = r),
                 list(from = 90, to = 1e9, pk = p1, rate = 0))
  boluses <- data.frame(time = c(0, 60), amount = c(140, 70))
  # Points either side of each switch, not on it (the plotted line carries
  # both values at a switch)
  g <- w$Time[w$Time > 0 & !(w$Time %in% c(40, 60, 90))]
  ref <- vapply(g, function(t) physiologyEventReference(pieces, boluses, t), numeric(2))
  i <- match(g, w$Time)
  expect_lt(max(abs(w$Plasma[i] / ref["Cp", ] - 1)), 1e-9)
  expect_lt(max(abs(w$`Effect Site`[i] / ref["Ce", ] - 1)), 1e-7)
  # The plasma concentration steps at the event (V1 halves); the amount does not
  before <- physiologyEventReference(pieces, boluses, 40 - 1e-9)[["Cp"]]
  after <- physiologyEventReference(pieces, boluses, 40 + 1e-9)[["Cp"]]
  expect_equal(after / before, p0$v1 / p1$v1, tolerance = 1e-6)
})

test_that("a bolus at the event's own time enters after the step, once", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "propofol", ]
  s <- physiologyEventNormal()
  s[["cardiac"]] <- 0.4
  ET <- data.frame(Time = 30, Event = "Physiology", Settings = physiologyEventEncode(s))
  build <- function(p) getDrugPK("propofol", 70, 170, 50, "male", row, physiology = p)
  PK <- physiologyEventPK(build, physiologyEventsFrom(ET))
  p0 <- PK$PK[["default"]]
  p1 <- PK$PK[["default@physiology1"]]
  DT <- data.frame(Drug = "propofol", Time = c(0, 30, 30), Dose = c(1, 1, 50),
                   Units = c("mg/kg", "mg/kg", "mcg/kg/min"))
  w <- simCpCe(DT, ET, PK, maximum = 120, plotRecovery = FALSE)$wide
  pieces <- list(list(from = 0, to = 30, pk = p0, rate = 0),
                 list(from = 30, to = 1e9, pk = p1, rate = 50 * 70 / 1000))
  boluses <- data.frame(time = c(0, 30), amount = c(70, 70))
  g <- w$Time[w$Time > 0 & w$Time != 30]
  ref <- vapply(g, function(t) physiologyEventReference(pieces, boluses, t), numeric(2))
  i <- match(g, w$Time)
  expect_lt(max(abs(w$Plasma[i] / ref["Cp", ] - 1)), 1e-9)
  expect_lt(max(abs(w$`Effect Site`[i] / ref["Ce", ] - 1)), 1e-7)
})

test_that("an oral dose absorbing across a step: the depot carries over, ka steps with the gut", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "metoprolol", ]
  s <- physiologyEventNormal()
  s[["cardiac"]] <- 0.6
  s[["gi"]] <- 3
  ET <- data.frame(Time = 45, Event = "Physiology", Settings = physiologyEventEncode(s))
  build <- function(p) getDrugPK("metoprolol", 70, 170, 50, "male", row, physiology = p)
  PK <- physiologyEventPK(build, physiologyEventsFrom(ET))
  p0 <- PK$PK[["default"]]
  p1 <- PK$PK[["default@physiology1"]]
  expect_equal(p1$ka_PO / p0$ka_PO, 3, tolerance = 1e-9)
  DT <- data.frame(Drug = "metoprolol", Time = 0, Dose = 100, Units = "mg PO")
  w <- simCpCe(DT, ET, PK, maximum = 240, plotRecovery = FALSE)$wide
  # The reference: a depot emptying at ka into the central compartment
  M <- function(p) {
    A <- matrix(0, 6, 6)
    A[1, 1:3] <- c(-(p$k10 + p$k12 + p$k13), p$k21, p$k31)
    A[2, 1:2] <- c(p$k12, -p$k21)
    A[3, c(1, 3)] <- c(p$k13, -p$k31)
    A[4, 1] <- p$ke0 / p$v1
    A[4, 4] <- -p$ke0
    A[1, 5] <- p$ka_PO
    A[5, 5] <- -p$ka_PO
    A
  }
  lag <- if (is.null(p0$tlag_PO)) 0 else p0$tlag_PO
  ref <- function(t) {
    x <- numeric(6)
    knots <- sort(unique(c(0, lag, 45, t)))
    knots <- knots[knots <= t]
    for (k in seq_along(knots)[-1]) {
      a <- knots[k - 1]
      # 100 mg in the engine's mcg (metoprolol is plotted in ng/mL)
      if (a == lag) x[5] <- x[5] + 1e5 * p0$bioavailability_PO
      p <- if (a < 45) p0 else p1
      x <- as.vector(referenceExpm(M(p) * (knots[k] - a)) %*% x)
    }
    c(Cp = x[1] / (if (t <= 45) p0 else p1)$v1, Ce = x[4])
  }
  g <- w$Time[w$Time > lag + 1 & w$Time != 45]
  r <- vapply(g, ref, numeric(2))
  i <- match(g, w$Time)
  expect_lt(max(abs(w$Plasma[i] / r["Cp", ] - 1)), 1e-8)
  expect_lt(max(abs(w$`Effect Site`[i] / r["Ce", ] - 1)), 1e-6)
})

test_that("physiology events and clinical events switch together (dexmedetomidine on bypass)", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "dexmedetomidine", ]
  s <- physiologyEventNormal()
  s[["cardiac"]] <- 2
  s[["liver"]] <- 0.5
  ET <- data.frame(Time = c(30, 50, 70), Event = c("CPB Start", "Physiology", "CPB End"),
                   Settings = c("", physiologyEventEncode(s), ""))
  build <- function(p) getDrugPK("dexmedetomidine", 7, 65, 0.5, "male", row, physiology = p)
  PK <- physiologyEventPK(build, physiologyEventsFrom(ET))
  sets <- names(PK$PK)
  pre <- PK$PK[[sets[1]]]
  on <- PK$PK[[grep("^CPBStart$", sets, value = TRUE)]]
  onP <- PK$PK[[grep("^CPBStart@physiology1$", sets, value = TRUE)]]
  postP <- PK$PK[[grep("^CPBEnd@physiology1$", sets, value = TRUE)]]
  DT <- data.frame(Drug = "dexmedetomidine", Time = c(0, 0, 90), Dose = c(1, 0.7, 0),
                   Units = c("mcg/kg", "mcg/kg/hr", "mcg/kg/hr"))
  w <- simCpCe(DT, ET, PK, maximum = 240, plotRecovery = FALSE)$wide
  r <- 0.7 * 7 / 60
  pieces <- list(list(from = 0, to = 30, pk = pre, rate = r),
                 list(from = 30, to = 50, pk = on, rate = r),
                 list(from = 50, to = 70, pk = onP, rate = r),
                 list(from = 70, to = 90, pk = postP, rate = r),
                 list(from = 90, to = 1e9, pk = postP, rate = 0))
  boluses <- data.frame(time = 0, amount = 7)
  g <- w$Time[w$Time > 0 & !(w$Time %in% c(30, 50, 70, 90))]
  ref <- vapply(g, function(t) physiologyEventReference(pieces, boluses, t)[["Cp"]], numeric(1))
  expect_lt(max(abs(w$Plasma[match(g, w$Time)] / ref - 1)), 1e-9)
})

test_that("without a physiology event nothing changes, and an event at normal physiology changes nothing", {
  DT <- data.frame(Drug = "propofol", Time = c(0, 0, 60), Dose = c(2, 100, 0),
                   Units = c("mg/kg", "mcg/kg/min", "mcg/kg/min"))
  ET0 <- data.frame(Time = 30, Event = "Intubation", Settings = "")
  plain <- simulateDrugsWithCovariates(DT, ET0, 70, 170, 50, "male", maximum = 120,
                                       plotRecovery = FALSE)
  ET1 <- rbind(ET0, data.frame(Time = 45, Event = "Physiology",
                               Settings = physiologyEventEncode(physiologyEventNormal())))
  same <- simulateDrugsWithCovariates(DT, ET1, 70, 170, 50, "male", maximum = 120,
                                      plotRecovery = FALSE)
  a <- plain$propofol$wide
  b <- same$propofol$wide
  b <- b[b$Time %in% a$Time & !duplicated(b$Time), ]
  a <- a[a$Time %in% b$Time & !duplicated(a$Time), ]
  expect_equal(b$Plasma, a$Plasma, tolerance = 1e-12)
  # With an event, the panel's physiology is not used: normal from 0
  s <- physiologyEventNormal(); s[["liver"]] <- 0.2
  phys <- PHYSIOLOGY_DEFAULT; phys[["liver"]] <- 0.2
  ET2 <- rbind(ET0, data.frame(Time = 45, Event = "Physiology", Settings = physiologyEventEncode(s)))
  ev <- simulateDrugsWithCovariates(DT, ET2, 70, 170, 50, "male", maximum = 120,
                                    plotRecovery = FALSE, physiology = phys)
  w <- ev$propofol$wide
  early <- w[w$Time > 0 & w$Time < 45, ]
  # (on the same time line: the event engine's, with an event at 45)
  ref <- same$propofol$wide
  expect_equal(early$Plasma, ref$Plasma[match(early$Time, ref$Time)], tolerance = 1e-12)
  late <- w[w$Time > 50, ]
  expect_gt(min(late$Plasma / ref$Plasma[match(late$Time, ref$Time)]), 1)
})

test_that("a drug the sliders cannot switch during a run says so and keeps normal physiology", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "phenytoin", ]
  s <- physiologyEventNormal(); s[["liver"]] <- 0.5
  build <- function(p) getDrugPK("phenytoin", 70, 170, 50, "male", row, physiology = p)
  PK <- physiologyEventPK(build, physiologyEventsFrom(
    data.frame(Time = 60, Event = "Physiology", Settings = physiologyEventEncode(s))))
  expect_type(PK$physiologyStepsSkipped, "character")
  expect_null(PK[["physiologyEvents"]])
})

# --- The inhaled agents --------------------------------------------------------

gasEventTable <- function(...) {
  # Through checkPhysiologyEvent(), as a decoded event is: a shunt not given
  # is the state's default, 50% with the tube (2026-11-28)
  over <- unlist(list(...))
  s <- if (length(over) == 0) physiologyEventNormal() else checkPhysiologyEvent(over)
  ev <- data.frame(Time = 20)
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- s[[f]]
  ev
}
gasDT <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                    Dose = c(2, 1, 1, 5))

test_that("an inhaled agent's physiology event at normal physiology changes nothing", {
  plain <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60)
  same <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60,
                        physiologyEvents = gasEventTable())
  tb <- same$timeLine
  keep <- !duplicated(tb, fromLast = TRUE)
  i <- match(tb[keep], plain$timeLine)
  ok <- !is.na(i)
  # The extra change point only moves the sub-steps of the uptake coupling
  expect_lt(max(abs(same$state$sevoflurane[keep, ][ok, ] - plain$state$sevoflurane[i[ok], ])), 1e-8)
})

test_that("a temperature step carries the agent in each tissue across, and MAC steps with it", {
  st <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60,
                      physiologyEvents = gasEventTable(temperature = 32, cardiac = 0.5))
  i <- which(st$timeLine == 20)
  expect_length(i, 2)
  expect_equal(st$bodyRow[i], 1:2)
  capacity <- function(body) {
    p <- gasPropertiesAt(body$temperature)
    l <- gasPartitionTissueGas(p[p$gas == "sevoflurane", ])
    v <- gasTissueVolumes(body)
    v * l[c("brain", "muscle", "fat", "brain")[seq_along(v)]]
  }
  b0 <- st$bodySteps$body[[1]]
  b1 <- st$bodySteps$body[[2]]
  # Both bodies split the vessel-rich group: one has cardiac output off normal
  expect_equal(gasStateCount(b0), 6L)
  before <- st$state$sevoflurane[i[1], ]
  after <- st$state$sevoflurane[i[2], ]
  # The agent itself is kept: a tissue's capacity is a volume of gas at the
  # body's temperature, so it is counted in litres at the machine
  # (gasMachineLitres(); capacity x tension alone gained 1.6% at 32 C)
  expect_equal(sum(after[3:6] * capacity(b1)) * gasMachineLitres(b1),
               sum(before[3:6] * capacity(b0)) * gasMachineLitres(b0), tolerance = 1e-12)
  expect_equal(gasMachineLitres(b0) / gasMachineLitres(b1), 305.15 / 310.15)
  # The alveoli keep their partial pressure; a cooled tissue holds the same
  # agent at a lower one.  The ideal circuit holds no gas: its entry, the
  # inspired gas, follows the uptake of the new body (CodeRabbit on PR #864),
  # here by two parts in a million, and since 2026-11-28 by two parts in a
  # thousand: a litre of fresh gas warms to 32 C, not 37, so it is 1.6% less
  # gas in the lungs, and the oxygen consumed is as much less a volume
  # (gasFreshGasExpansion(), gasStpdFactor())
  # Since the water vapour follows body temperature (Buck 1981) the alveoli
  # no longer keep their partial pressure exactly: at 32 C the vapour takes
  # 11 Torr less, the dry gases 1.6% more of the pressure, and the lungs draw
  # that much gas from the circuit at the inspired composition
  # (gasStateAcrossPressure()), here raising the alveolar sevoflurane by 1%
  # (and by 2% since carbon dioxide became a state, 2026-11-29: the
  # capillary blood keeps its carbon dioxide content, so in the cooled lung
  # its tension, and the alveolar gas's, is a fifth lower, and that room too
  # is filled from the circuit)
  expect_gt(after[2], before[2])
  expect_equal(after[2], before[2], tolerance = 2.5e-2)
  co2 <- st$carbonDioxide[i, 1]
  expect_lte(after[2] - before[2],
             (gasHumidityRatio(b1) - gasHumidityRatio(b0) +
                (co2[1] - co2[2]) / GAS_ALVEOLAR_TORR) * max(before[1], after[1]) * 1.001)
  # and since the fifth piece by one part in a hundred: the cooled body
  # consumes 29% less oxygen (a Q10 of 2.0, gasMetabolicFactor()), so less
  # make-up gas is drawn from the circuit
  expect_equal(after[1], before[1], tolerance = 1.5e-2)
  expect_true(all(after[3:6] < before[3:6]))
  # MAC is lower at 32 C, so the summed MAC steps up at the same alveolar
  mac <- st$results[st$results$Drug == "MAC", ]
  m <- mac$Y[mac$Time == 20]
  expect_gt(m[2], m[1])
  # The time until threshold is computed per segment, on each segment's body
  w <- gasWashout(st, data.frame(Time = gasDT$Time, Drug = gasDT$Drug, Dose = gasDT$Dose), weight = 70)
  expect_length(w$segments, 2)
  r <- gasRecoveryTime(w, "sevoflurane", 1)
  expect_length(r, length(st$timeLine))
  expect_true(all(is.finite(r)))
  entries <- gasDrugEntries(st, gasDT, maximum = 60, washout = w, age = 40)
  expect_true(all(c("sevoflurane", "MAC") %in% names(entries)))
})

test_that("the Visualizer draws a cardiac-output step", {
  co <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60,
                      physiologyEvents = gasEventTable(cardiac = 0.5))
  entries <- gasDrugEntries(co, gasDT, maximum = 60, age = 40)
  run <- viewerGasRun(entries$sevoflurane, 0, 60)
  expect_length(run$cardiacOutput, length(run$t))
  expect_equal(range(run$cardiacOutput), co$bodySteps$body[[1]]$Q_cardiac * c(0.5, 1))
  expect_length(run$physiologySteps, 2)
  expect_equal(run$physiologySteps[[2]]$time, 20 * 60)
  expect_equal(run$physiologySteps[[2]]$cardiac, 0.5)
  expect_null(run$tissueCapacity)
  expect_null(run$capacityScale)
  expect_equal(run$version, 2)
})

# A patient cooled at 20 minutes and rewarmed at 40 (Steven L. Shafer,
# 2026-12-07: "Patients are cooled (often unintentionally, which is
# potentially harmful) and then rewarmed"): until then the Visualizer refused
# a run whose temperature stepped.  Each tissue's capacity is carried per
# time, and the agent it holds does not jump at the step, though its partial
# pressure does.
test_that("the Visualizer draws a patient cooled and rewarmed, the agent conserved at each step", {
  ev <- rbind(gasEventTable(temperature = 32), { e <- gasEventTable(); e$Time <- 40; e })
  cold <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60, physiologyEvents = ev)
  entries <- gasDrugEntries(cold, gasDT, maximum = 60, age = 40)
  run <- viewerGasRun(entries$sevoflurane, 0, 60)
  n <- length(run$t)
  expect_equal(run$version, 3)
  expect_named(run$tissueCapacity, c("vrg", "mg", "fg"))
  for (k in names(run$tissueCapacity)) expect_length(run$tissueCapacity[[k]], n)
  expect_length(run$capacityScale, n)
  t <- run$t / 60
  i20 <- which(abs(t - 20) < 1e-9)
  i40 <- which(abs(t - 40) < 1e-9)
  expect_length(i20, 1)
  expect_length(i40, 1)
  # The capacities: each tissue's tissue:gas coefficient at 32 C over 37 C
  bodies <- cold$bodySteps$body
  coef <- function(b) {
    q <- gasPropertiesOf(b)
    gasPartitionTissueGas(q[q$gas == "sevoflurane", ])
  }
  ratio <- coef(bodies[[2]]) / coef(bodies[[1]])
  expect_equal(run$tissueCapacity$vrg[i20] / run$tissueCapacity$vrg[i20 - 1], ratio[["brain"]])
  expect_equal(run$tissueCapacity$mg[i20] / run$tissueCapacity$mg[i20 - 1], ratio[["muscle"]])
  expect_equal(run$tissueCapacity$fg[i20] / run$tissueCapacity$fg[i20 - 1], ratio[["fat"]])
  expect_equal(run$tissueCapacity$fg[i40], run$tissueCapacity$fg[1])
  expect_equal(run$capacityScale[i20],
               gasMachineLitres(bodies[[2]]) / gasMachineLitres(bodies[[1]]))
  expect_equal(run$capacityScale[c(1, i40)], c(1, 1))
  # The MAC in force at each time, as the plot's MAC panel takes it
  # (Devin's review of PR 1204)
  macOf <- function(b) {
    q <- gasPropertiesOf(b)
    macForAge(q$MAC40[q$gas == "sevoflurane"], 40)
  }
  expect_equal(run$macAt[c(1, i20, i40)], c(macOf(bodies[[1]]), macOf(bodies[[2]]), macOf(bodies[[3]])))
  expect_lt(run$macAt[i20], run$macAt[1])
  # The largest capacity is the one reserved for the glass or box
  for (k in names(run$tissueCapacity))
    expect_equal(run$capacity[[k]], max(run$tissueCapacity[[k]]))
  # The agent each tissue holds: across each step it changes by about what
  # one interval's uptake changes it by, where the capacity held fixed would
  # read a loss (cooling) or a gain (rewarming) of the agent
  for (k in names(run$tissueCapacity)) {
    held <- run$tissueCapacity[[k]] * run$capacityScale * run$p[[k]]
    for (i in c(i20, i40)) {
      across <- held[i] - held[i - 1]
      before <- held[i - 1] - held[i - 2]
      after <- held[i + 1] - held[i]
      expect_lt(abs(across), 2 * max(abs(before), abs(after)))
      fixed <- run$tissueCapacity[[k]][i - 1] * run$capacityScale[i - 1] *
        (run$p[[k]][i] - run$p[[k]][i - 1])
      expect_gt(abs(fixed), 20 * abs(across))
    }
  }
})

# An endobronchial tube pulled back during the run (Shafer, 2026-11-19, for a
# teaching video: five minutes in one bronchus, then an hour at 1 MAC): only
# the lungs' capacity changes, the ventilated lung holding its share of the
# alveolar gas, so the run carries it per time and the tissues' are the run's.
test_that("the Visualizer draws an intubation that steps, with the lungs' capacity in force at each time", {
  tube <- rbind({ e <- gasEventTable(endobronchial = 1); e$Time <- 0; e },
                { e <- gasEventTable(); e$Time <- 5; e })
  st <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60, physiologyEvents = tube)
  entries <- gasDrugEntries(st, gasDT, maximum = 60, age = 40)
  run <- viewerGasRun(entries$sevoflurane, 0, 60)
  both <- getGasBody(70)$V_alveolar
  one <- both * ENDOBRONCHIAL_VENTILATED_VOLUME_SHARE
  # Drawn at both lungs; one lung's gas until the tube is pulled back
  expect_equal(run$capacity$lungs, both)
  expect_equal(run$volume$lungs, both)
  expect_length(run$lungsCapacity, length(run$t))
  expect_true(all(run$lungsCapacity[run$t < 300] == one))
  expect_true(all(run$lungsCapacity[run$t >= 300] == both))
  # The tissues' capacities are those of a run without the tube
  plain <- viewerGasRun(gasDrugEntries(simulateGases(gasDT, weight = 70, age = 40, maximum = 60),
                                       gasDT, maximum = 60, age = 40)$sevoflurane, 0, 60)
  expect_equal(run$capacity[c("vrg", "mg", "fg")], plain$capacity[c("vrg", "mg", "fg")])
  expect_null(plain$lungsCapacity)
  # Arterial blood is below end-tidal while half the output is shunted, and
  # close under it afterwards, at the 10% shunt under anesthesia
  # (2026-11-28; at end-tidal until then); the saturation is sent with it
  early <- which(run$t > 30 & run$t < 290)
  late <- which(run$t > 310)
  expect_true(all(run$arterial[early] < run$p$lungs[early]))
  expect_true(all(run$arterial[late] < run$p$lungs[late]))
  expect_true(all(run$arterial[late] > 0.9 * run$p$lungs[late]))
  expect_true(all(run$saturation[early] < 90))
  # (the venous blood takes a few minutes to fill again once both lungs are
  # ventilated: the oxygen stored in venous blood, 2026-12-02)
  expect_true(all(run$saturation[late] > 90))
  expect_true(all(run$saturation[run$t > 600] > 99))
  # The steps the viewer shows: endobronchial from the start, tracheal at 5 min
  expect_length(run$physiologySteps, 2)
  expect_true(run$physiologySteps[[1]]$endobronchial)
  expect_false(run$physiologySteps[[2]]$endobronchial)
  expect_equal(run$physiologySteps[[2]]$time, 300)
  # The uptake the tissues' amounts give is the blood's, through the lung
  # that is ventilated: (1 - shunt) x cardiac output x blood:gas x (alveolar
  # - mixed venous), on either side of the step
  pr <- gasPropertiesAt(NULL); pr <- pr[pr$gas == "sevoflurane", ]
  capacity <- unlist(run$capacity[c("vrg", "mg", "fg")])
  held <- function(i) sum(capacity * c(run$p$vrg[i], run$p$mg[i], run$p$fg[i]))
  uptake <- function(i) (held(i + 1) - held(i - 1)) / ((run$t[i + 1] - run$t[i - 1]) / 60)
  blood <- function(i, shunt) (1 - shunt) * run$cardiacOutput[i] * pr$lambda_blood * (run$p$lungs[i] - run$venous[i])
  expect_equal(uptake(200), blood(200, ENDOBRONCHIAL_SHUNT_FRACTION), tolerance = 0.02)
  expect_equal(uptake(1200), blood(1200, GAS_SHUNT_ANESTHESIA), tolerance = 0.02)
  # A window after the step holds one capacity, so none is sent per time
  after <- viewerGasRun(entries$sevoflurane, 10, 60)
  expect_null(after$lungsCapacity)
  expect_equal(after$capacity$lungs, both)
})

# --- The event table -----------------------------------------------------------

test_that("a Physiology row needs readable settings wherever an event table is read", {
  s <- physiologyEventNormal(); s[["cardiac"]] <- 0.5
  good <- eventTableRows(c(10, 20), c("Intubation", "Physiology"), c("", physiologyEventEncode(s)))
  expect_true(validateEventTableInput(good))
  bad <- eventTableRows(20, "Physiology", "cardiac=99")
  expect_error(validateEventTableInput(bad), "Apply in the Physiology panel")
  expect_error(validateEventTableInput(eventTableRows(20, "Physiology", "")), "Apply in the Physiology panel")
  # A table with no Settings column (a scenario, the API) is still read
  expect_true(validateEventTableInput(data.frame(Time = 10, Event = "Intubation")))
  # A link: an unreadable Physiology row is dropped, a readable one kept,
  # and another event's settings are emptied
  link <- list(Time = c(10, 20, 30), Event = c("Intubation", "Physiology", "Physiology"),
               Settings = c("liver=0.5", physiologyEventEncode(s), "<script>"))
  r <- restoredEventTable(link, getEventDefaults(), eventTableInit)
  expect_true(r$changed)
  expect_equal(r$table$Time, c(10, 20))
  expect_equal(r$table$Settings, c("", physiologyEventEncode(s)))
  # Settings show only what is off normal
  expect_identical(physiologyEventEncode(s), "cardiac=0.5")
  expect_identical(physiologyEventEncode(physiologyEventNormal()), "normal")
  expect_equal(physiologyEventDecode("normal"), physiologyEventNormal())
})

test_that("the hover tip names the Physiology event under the pointer", {
  s <- physiologyEventNormal(); s[["liver"]] <- 0.2
  ET <- eventTableRows(c(10, 60), c("Intubation", "Physiology"), c("", physiologyEventEncode(s)))
  tip <- physiologyEventHover(ET, 61, 180, gas = FALSE)
  expect_equal(tip$time, 60)
  expect_match(tip$text, "Liver x0.2")
  expect_null(physiologyEventHover(ET, 100, 180))
  expect_null(physiologyEventHover(ET[1, ], 10, 180))
})

test_that("the workbook records the physiology events in place of the panel", {
  s <- physiologyEventNormal(); s[["renal"]] <- 0.3
  events <- physiologyEventsFrom(eventTableRows(45, "Physiology", physiologyEventEncode(s)))
  rows <- physiologyCovariateRows(c(liver = 2), 37, 0, FALSE, events)
  # (and the I:E ratio, which is no part of an event: one setting for the
  # run, 2026-11-28)
  expect_equal(nrow(rows), 3)
  expect_match(rows$Value[1], "normal physiology until the first")
  expect_match(rows$Value[2], "Kidney x0.3")
  expect_equal(rows$Value[3], "1:2")
})

test_that("the Visualizer of an intravenous drug follows the physiology events", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "propofol", ]
  s <- physiologyEventNormal(); s[["cardiac"]] <- 0.5
  ET <- eventTableRows(40, "Physiology", physiologyEventEncode(s))
  events <- physiologyEventsFrom(ET)
  PK <- physiologyEventPK(function(p) getDrugPK("propofol", 70, 170, 50, "male", row, physiology = p),
                          events)
  entry <- PK
  entry$ET <- ET
  inForce <- viewerSetsInForce(entry, PK$PK, c(0, 39, 40, 100), 180)
  expect_equal(inForce, c("default", "default", "default@physiology1", "default@physiology1"))
  steps <- viewerPhysiologySteps(events, 10)
  expect_equal(vapply(steps, `[[`, 0, "time"), c(600, 2400))
  expect_equal(steps[[2]]$cardiac, 0.5)
})

test_that("Apply records the panel's settings in the event table (Shafer, 2026-12-04)", {
  local_mocked_bindings(outputComments = function(...) {})
  # The Events panel is switched on, so that the event is seen (Shafer,
  # 2026-11-19: "I triggered events, but the event plot did not appear")
  shown <- NULL
  local_mocked_bindings(updateCheckboxGroupInput = function(session, inputId, ..., selected = NULL) {
    if (identical(inputId, "addedPlots")) shown <<- selected
  })
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  withr::defer(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00",
                      maximum = "240", weight = 70, weightUnit = "1", height = 170,
                      heightUnit = "1", age = 40, ageUnit = "1", sex = "male")
    # A staged change reaches nothing until Apply
    session$setInputs(physiology_cardiac = log10(0.5), physiology_temperature = 34)
    expect_equal(nrow(eventTable()), 0)
    expect_equal(physiology()[["cardiac"]], 1)
    expect_equal(bodyTemperature(), 37)
    session$setInputs(physiologyTime = "abc", physiologyApply = 1)
    expect_equal(nrow(eventTable()), 0)
    session$setInputs(physiologyTime = "30", physiologyApply = 2)
    ET <- eventTable()
    expect_equal(ET$Time, 30)
    expect_equal(ET$Event, "Physiology")
    x <- physiologyEventDecode(ET$Settings)
    expect_equal(x[["cardiac"]], 0.5, tolerance = 1e-9)
    expect_equal(x[["temperature"]], 34)
    expect_equal(nrow(physiologyEvents()), 1)
    # normal until the event
    expect_equal(physiology()[["cardiac"]], 1)
    expect_true(PLOT_ID_EVENTS %in% shown)
    # An empty or negative time is not time 0 (Gemini's round-5 audit, E-02)
    session$setInputs(physiology_cardiac = log10(2))
    for (blank in list("", "  ", "-5"))  {
      session$setInputs(physiologyTime = blank, physiologyApply = input$physiologyApply + 1)
      expect_equal(eventTable()$Time, 30)
    }
    # A second event at the same time takes the first's place (E-03)
    session$setInputs(physiologyTime = "30", physiologyApply = input$physiologyApply + 1)
    ET <- eventTable()
    expect_equal(ET$Time, 30)
    expect_equal(physiologyEventDecode(ET$Settings)[["cardiac"]], 2, tolerance = 1e-9)
    # At time 0, the default, the physiology is in force from the start, as
    # the sliders were without events, and the engines are handed it as the
    # sliders' settings (physiologyEventsAfterStart())
    session$setInputs(physiologyTime = "0", physiologyApply = input$physiologyApply + 1)
    expect_equal(eventTable()$Time, c(0, 30))
    expect_equal(physiology()[["cardiac"]], 2, tolerance = 1e-9)
    expect_equal(bodyTemperature(), 34)
    # Add event never offers Physiology, which has no settings to record
    session$setInputs(clickTimeEvent = "50", clickEvent = "Physiology", addEventBtn = 1)
    expect_equal(nrow(eventTable()), 2)
  })
})

test_that("Apply is enabled only while a staged change differs from what is in force, and Reset needs Apply", {
  local_mocked_bindings(outputComments = function(...) {})
  states <- list()
  local_mocked_bindings(toggleState = function(id = NULL, condition, ...) {
    if (identical(id, "physiologyApply")) states[[length(states) + 1]] <<- isTRUE(condition)
  }, .package = "shinyjs")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  withr::defer(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    enabled <- function() { session$flushReact(); states[[length(states)]] }
    session$setInputs(timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00",
                      maximum = "240", weight = 70, weightUnit = "1", height = 170,
                      heightUnit = "1", age = 40, ageUnit = "1", sex = "male",
                      physiologyTime = "0", physiology_cardiac = 0, physiology_ie = "2")
    expect_false(enabled())
    session$setInputs(physiology_cardiac = log10(0.5))
    expect_true(enabled())
    session$setInputs(physiologyApply = 1)
    expect_false(enabled())
    # At 20 minutes the event at 0 is in force: the same settings are no change
    session$setInputs(physiologyTime = "20")
    expect_false(enabled())
    # ... and normal there is: back to normal at 20 minutes
    session$setInputs(physiology_cardiac = 0)
    expect_true(enabled())
    session$setInputs(physiologyApply = 2)
    expect_equal(eventTable()$Time, c(0, 20))
    expect_equal(physiologyEventDecode(eventTable()$Settings[2]), physiologyEventNormal())
    expect_false(enabled())
    # The I:E ratio is one setting for the run, applied with no event
    session$setInputs(physiology_ie = "3")
    expect_true(enabled())
    expect_equal(ieRatio(), GAS_IE_DEFAULT)
    session$setInputs(physiologyApply = 3)
    expect_equal(ieRatio(), 3)
    expect_equal(nrow(eventTable()), 2)
    expect_false(enabled())
    # Reset to normal stages normal physiology; nothing changes until Apply
    session$setInputs(physiologyTime = "0", physiology_cardiac = log10(0.5))
    expect_false(enabled())
    session$setInputs(physiologyReset = 1)
    expect_equal(physiology()[["cardiac"]], 0.5, tolerance = 1e-2)
    # (the browser reports the controls Reset moved)
    session$setInputs(physiology_cardiac = 0, physiology_ie = "2")
    expect_true(enabled())
    expect_equal(physiology()[["cardiac"]], 0.5, tolerance = 1e-2)
    session$setInputs(physiologyApply = 4)
    expect_equal(physiology()[["cardiac"]], 1)
    expect_equal(ieRatio(), GAS_IE_DEFAULT)
  })
})

test_that("an event at time 0 alone draws what the sliders drew (propofol at half cardiac output)", {
  DT <- data.frame(Drug = "propofol", Time = c(0, 0), Dose = c(150, 100),
                   Units = c("mg", "mcg/kg/min"))
  phys <- PHYSIOLOGY_DEFAULT
  phys[["cardiac"]] <- 0.5
  ET <- physiologyEventRecord(eventTableInit, 0, c(cardiac = 0.5))$table
  events <- physiologyEventsFrom(ET)
  # what the app hands the engines (R/physiologyApply.R)
  expect_equal(nrow(physiologyEventsAfterStart(events)), 0)
  start <- physiologyEventInForce(events, 0)
  expect_equal(start[names(PHYSIOLOGY_DEFAULT)], phys)
  slider <- simulateDrugsWithCovariates(DT, eventTableInit, 70, 170, 50, "male", maximum = 60,
                                        plotRecovery = FALSE, physiology = phys)$propofol$wide
  applied <- simulateDrugsWithCovariates(DT, eventTableInit, 70, 170, 50, "male", maximum = 60,
                                         plotRecovery = FALSE,
                                         physiology = start[names(PHYSIOLOGY_DEFAULT)])$propofol$wide
  expect_identical(applied, slider)
  # the pinned values, at half cardiac output
  at <- function(w, t, site = "Plasma") seriesStepAt(w$Time, w[[site]], t)
  normal <- simulateDrugsWithCovariates(DT, eventTableInit, 70, 170, 50, "male", maximum = 60,
                                        plotRecovery = FALSE)$propofol$wide
  expect_gt(at(applied, 1), at(normal, 1))
  # The event engine, had the event at 0 gone to it, differs by a few tenths
  # of a per cent in the first minutes (26.60 against 26.65 mcg/mL at 1
  # minute), which is why the app hands an event at 0 alone to the engines
  # as the sliders' settings (R/physiologyApply.R)
  ev <- simulateDrugsWithCovariates(DT, ET, 70, 170, 50, "male", maximum = 60,
                                    plotRecovery = FALSE)$propofol$wide
  expect_equal(at(ev, c(1, 10, 60)), at(applied, c(1, 10, 60)), tolerance = 5e-3)
  expect_equal(at(ev, c(1, 10, 60), "Effect Site"), at(applied, c(1, 10, 60), "Effect Site"),
               tolerance = 1e-2)
})

test_that("an event at time 0 alone gives the gas run the sliders gave (32 C)", {
  DT <- data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = 0,
                   Dose = c(2, 2, 6.2), Units = c("%", "L/min", "L/min (FGC)"))
  ET <- physiologyEventRecord(eventTableInit, 0, c(temperature = 32))$table
  start <- physiologyEventInForce(physiologyEventsFrom(ET), 0)
  slider <- simulateGases(DT, weight = 70, age = 40, maximum = 30, temperature = 32,
                          physiology = c(PHYSIOLOGY_DEFAULT[names(PHYSIOLOGY_DEFAULT) != "temperature"],
                                         temperature = 32))
  applied <- simulateGases(DT, weight = 70, age = 40, maximum = 30,
                           temperature = start[["temperature"]],
                           physiology = start[names(PHYSIOLOGY_DEFAULT)],
                           altitude = start[["altitude"]],
                           endobronchial = start[["endobronchial"]] == 1,
                           haemoglobin = start[["haemoglobin"]], shunt = start[["shunt"]],
                           metabolism = start[["metabolism"]],
                           respiratoryQuotient = start[["respiratoryQuotient"]],
                           bicarbonate = start[["bicarbonate"]])
  expect_equal(applied$results, slider$results)
  # the event machinery, had it been handed the event at 0, steps nowhere
  ev <- simulateGases(DT, weight = 70, age = 40, maximum = 30,
                      physiologyEvents = physiologyEventsFrom(ET))
  expect_equal(ev$results$brain, applied$results$brain, tolerance = 1e-6)
})

test_that("a link from before Apply with the controls off normal and no events reads as an event at time 0", {
  input <- list(physiology_cardiac = log10(0.5), physiology_temperature = 34,
                endobronchialIntubation = FALSE, physiology_shunt = 50)
  # no shuntRule: from before the shunt under anesthesia, so 50% without the
  # tube was hidden and never applied
  x <- physiologyLinkEvent(input, list(), eventTableInit)
  expect_equal(x[["cardiac"]], 0.5, tolerance = 1e-2)
  expect_equal(x[["temperature"]], 34)
  expect_equal(x[["shunt"]], GAS_SHUNT_ANESTHESIA)
  # with the rule, the slider stands
  x <- physiologyLinkEvent(input, list(shuntRule = SHUNT_BOOKMARK_RULE), eventTableInit)
  expect_equal(x[["shunt"]], 0.5)
  # at normal, nothing to add
  expect_null(physiologyLinkEvent(list(physiology_cardiac = 0), list(), eventTableInit))
  # with a physiology event the controls only set the next event: nothing added
  ET <- physiologyEventRecord(eventTableInit, 40, c(cardiac = 2))$table
  expect_null(physiologyLinkEvent(input, list(), ET))
  # untrusted values are read as normal
  expect_null(physiologyLinkEvent(list(physiology_cardiac = list(1, 2), physiology_temperature = "x"),
                                  list(), eventTableInit))
})

test_that("a link carries no staged control and no Apply press, but the applied I:E ratio", {
  expect_true(all(c("physiologyApply", "physiologyTime", "physiology_cardiac",
                    "physiology_temperature", "physiology_ie", "endobronchialIntubation")
                  %in% PHYSIOLOGY_CONTROL_INPUTS))
  src <- gsub("\\s+", "", paste(deparse(app_server), collapse = ""))
  expect_match(src, "PHYSIOLOGY_CONTROL_INPUTS", fixed = TRUE)
  expect_match(src, "state$values$ieRatio<-ieRatio()", fixed = TRUE)
  # and onRestored() reads a link from before Apply as an event at time 0
  expect_match(src, "physiologyLinkEvent(state$input,state$values,ET)", fixed = TRUE)
})

# --- ChatGPT's adversarial review of PR #796 (at 1f8a80e), each failing there --

reviewEvent <- function(time = 40, ...) {
  s <- physiologyEventNormal()
  over <- list(...)
  for (n in names(over)) s[[n]] <- over[[n]]
  eventTableRows(time, "Physiology", physiologyEventEncode(s))
}

test_that("finding 1: with an event at time 0 the pump plans on that physiology", {
  DT <- data.frame(Drug = "propofol", Time = 0, Dose = 3, Units = TCI_UNIT_PLASMA)
  ev <- simulateDrugsWithCovariates(DT, reviewEvent(0, cardiac = 0.5), 70, 170, 50, "male",
                                    maximum = 60, plotRecovery = FALSE)$propofol$wide
  phys <- PHYSIOLOGY_DEFAULT
  phys[["cardiac"]] <- 0.5
  sl <- simulateDrugsWithCovariates(DT, eventTableInit, 70, 170, 50, "male", maximum = 60,
                                    plotRecovery = FALSE, physiology = phys)$propofol$wide
  at <- function(w, t) seriesStepAt(w$Time, w$Plasma, t)
  expect_equal(at(ev, c(1 / 6, 60)), c(3, 3), tolerance = 1e-3)
  expect_equal(at(ev, c(1 / 6, 60)), at(sl, c(1 / 6, 60)), tolerance = 1e-6)
})

test_that("finding 2: a measurement that gives no fit keeps the drugs' physiology events", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "propofol", ]
  events <- physiologyEventsFrom(reviewEvent(40, cardiac = 0.5))
  normal <- list(propofol = getDrugPK("propofol", 70, 170, 50, "male", row))
  priors <- list(propofol = physiologyEventPK(
    function(p) getDrugPK("propofol", 70, 170, 50, "male", row, physiology = p), events))
  out <- bayesianAtPhysiology(normal, priors, function(drug, individual) stop("no rebuild"))
  expect_false(is.null(out$propofol[["physiologyEvents"]]))
  expect_identical(names(out$propofol$PK), names(priors$propofol$PK))
})

test_that("finding 3: a bookmark carries no Create event press or time", {
  expect_true(all(c("physiologyCreateEvent", "physiologyCreateEventBtn", "physiologyEventTime")
                  %in% bookmarksToExclude))
})

test_that("finding 4: a rate into the tissue depot keeps normal physiology, and says so, not stops", {
  DT <- data.frame(Drug = "bupivacaine", Time = c(0, 90), Dose = c(10, 0),
                   Units = c("mg/hr RA", "mg/hr RA"))
  plain <- simulateDrugsWithCovariates(DT, eventTableInit, 70, 170, 50, "male",
                                       maximum = 180, plotRecovery = FALSE)$bupivacaine
  ev <- simulateDrugsWithCovariates(DT, reviewEvent(40, cardiac = 0.5), 70, 170, 50, "male",
                                    maximum = 180, plotRecovery = FALSE)$bupivacaine
  expect_type(ev$physiologyEventsIgnored, "character")
  expect_equal(seriesStepAt(ev$wide$Time, ev$wide$Plasma, c(30, 60, 120)),
               seriesStepAt(plain$wide$Time, plain$wide$Plasma, c(30, 60, 120)), tolerance = 1e-12)
  expect_false(viewerFollowsPhysiologyEvents(ev))
})

test_that("findings 5 and 6: a repeated time reads after its step, a time before it towards the value before", {
  t <- c(0, 10, 20, 20, 30)
  y <- c(0, 1, 1.4444, 1.2463, 2)
  expect_equal(seriesStepAt(t, y, 20), 1.2463)
  expect_equal(seriesStepAt(t, y, 19.99), 1 + 0.999 * 0.4444, tolerance = 1e-9)
  expect_equal(seriesStepAt(t, y, 25), (1.2463 + 2) / 2)
  expect_equal(seriesStepAt(t, y, c(-1, 40)), c(0, 2))
  # The gas brain tension at the step's time is the value after it
  st <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60,
                      physiologyEvents = gasEventTable(temperature = 32))
  entries <- gasDrugEntries(st, gasDT, maximum = 60, age = 40)
  after <- st$state$sevoflurane[which(st$timeLine == 20)[2], 3]
  expect_equal(hoverConcentration(entries$sevoflurane$results, 20)$value, after)
})

test_that("finding 7: the Visualizer shows no event a blocked drug did not undergo", {
  entry <- list(drug = "phenytoin")
  expect_false(viewerFollowsPhysiologyEvents(entry))
})

test_that("finding 9: a gas run's body is the one in force at time 0", {
  st <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60,
                      physiologyEvents = { e <- gasEventTable(temperature = 28); e$Time <- 0; e })
  expect_equal(st$body$temperature, 28)
})

test_that("finding 10: a Settings string with an empty field is refused", {
  expect_null(physiologyEventDecode("cardiac=0.5;"))
  expect_null(physiologyEventDecode(";cardiac=0.5"))
  expect_null(physiologyEventDecode("cardiac=0.5;;liver=1"))
  expect_null(physiologyEventDecode(""))
  expect_false(is.null(physiologyEventDecode("cardiac=0.5;liver=1")))
})

# --- Events that did not appear (Shafer, 2026-12-03) ---------------------------

test_that("a drug rebuilt per dose size is still simulated with a physiology event", {
  # pkRebuildArgs() read "PK$physiology", which at normal physiology is not
  # there and so reached `physiologyStepsSkipped`, a sentence: "$ operator is
  # invalid for atomic vectors", and the plot area said only that
  s <- physiologyEventNormal(); s[["cardiac"]] <- 0.5
  for (time in c(0, 30)) {
    ET <- eventTableRows(time, "Physiology", physiologyEventEncode(s))
    for (drug in list(c("insulinRegular", "U SC"), c("lixisenatide", "mcg SC"),
                      c("maraviroc", "mg PO"), c("maribavir", "mg PO"))) {
      DT <- data.frame(Drug = drug[1], Time = c(0, 45), Dose = c(10, 20), Units = drug[2])
      with <- simulateDrugsWithCovariates(DT, ET, 70, 170, 50, "male", maximum = 120,
                                          plotRecovery = FALSE)[[drug[1]]]
      # These models cannot switch physiology during a run
      # (physiologyEventsBlocked()), so the drug is held at normal physiology
      without <- simulateDrugsWithCovariates(DT, eventTableInit, 70, 170, 50, "male",
                                             maximum = 120, plotRecovery = FALSE)[[drug[1]]]
      expect_equal(with$wide$Plasma, without$wide$Plasma, info = drug[1])
    }
  }
  # The rebuild's physiology is the PK's own, and none where it has none
  PK <- list(drug = "insulinRegular", physiologyStepsSkipped = "its model cannot switch")
  expect_null(pkRebuildArgs(PK)$physiology)
  PK[["physiology"]] <- list(factors = c(liver = 0.5))
  expect_equal(pkRebuildArgs(PK)$physiology, c(liver = 0.5))
})

test_that("the hover tip is shown anywhere on the event's label, on its own row", {
  s <- physiologyEventNormal(); s[["liver"]] <- 0.2
  t <- physiologyEventNormal(); t[["renal"]] <- 0.3
  ET <- eventTableRows(c(10, 60, 70), c("Intubation", "Physiology", "Physiology"),
                       c("", physiologyEventEncode(s), physiologyEventEncode(t)))
  # The label runs to the right of the event's time: 66 pixels of a panel 381
  # wide, 31 minutes of 180.  Only its first 2% answered
  share <- eventLabelShare(list(range = list(left = 100, right = 481)))
  expect_equal(share, PHYSIOLOGY_EVENT_LABEL_PIXELS / 381)
  y <- eventLabelY(3)
  expect_equal(y, c(0.875, 0.625, 0.375))
  for (x in c(58, 60, 65, 80, 90))
    expect_equal(physiologyEventHover(ET, x, 180, gas = FALSE, y = y[2], label = share)$time, 60,
                 info = x)
  expect_null(physiologyEventHover(ET, 55, 180, y = y[2], label = share))
  expect_null(physiologyEventHover(ET, 93, 180, y = y[2], label = share))
  # The second label, a row lower, overlaps the first in time: the row decides
  tip <- physiologyEventHover(ET, 80, 180, gas = FALSE, y = y[3], label = share)
  expect_equal(tip$time, 70)
  expect_match(tip$text, "Kidney x0.3")
  # ... and on a row with no Physiology label there is none
  expect_null(physiologyEventHover(ET, 80, 180, y = y[1], label = share))
  # Without the pointer's height, the label that starts last
  expect_equal(physiologyEventHover(ET, 80, 180, label = share)$time, 70)
  # Drawn at twice the pixels, the label is twice as many of them
  expect_equal(eventLabelShare(list(range = list(left = 200, right = 962)), 2), share)
  # What the browser sends is untrusted: anything else is the narrow share
  for (e in list(NULL, "x", list(), list(range = "a"), list(range = list(left = 5)),
                 list(range = list(left = 9, right = 3)), list(range = list(left = list(1), right = 2))))
    expect_equal(eventLabelShare(e), PHYSIOLOGY_EVENT_HOVER_SHARE)
  expect_equal(eventLabelShare(list(range = list(left = 0, right = 381)), "x"), share)
  expect_null(physiologyEventHover(ET, 80, 180, y = "a", label = "b"))
  # The Events panel draws its labels at eventLabelY()
  plot <- simulationPlot(
    drugs = simulateDrugsWithCovariates(
      data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg"), ET, 70, 170, 50, "male",
      maximum = 180, plotRecovery = FALSE),
    events = ET, drugDefaults = getDrugDefaultsGlobal(), eventDefaults = getEventDefaults(),
    xBreaks = seq(0, 180, 30), xLabels = seq(0, 180, 30), xAxisLabel = "Time (minutes)",
    xMaximum = 180, plotEvents = TRUE)
  drawn <- plot$plotResults[plot$plotResults$Wrap == PLOT_NAME_EVENTS, ]
  expect_equal(drawn$Time, ET$Time)
  expect_equal(drawn$Y, y)
})

test_that("the app still draws a dose-size drug once a physiology event is created", {
  local_mocked_bindings(outputComments = function(...) {})
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  withr::defer(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = 180,
      minimum = 0, plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid",
      effectsiteLinetype = "solid", weight = 70, weightUnit = "1", height = 170,
      heightUnit = "1", age = 40, ageUnit = "1", sex = "male", showThreshold = FALSE,
      normalization = "none", typical = "Range", logY = FALSE, physiology_liver = 0,
      physiology_renal = 0, physiology_cardiac = 0, physiology_gi = 0,
      physiology_temperature = 37, addedPlots = character(0))
    session$env$setDoseTable(
      data.frame(Drug = c("propofol", "insulinRegular"), Time = "0", Dose = c("100", "10"),
                 Units = c("mg", "U SC")), timeFormat("minutes", "relative"))
    session$elapse(1000)
    expect_null(plotMessage())
    session$setInputs(physiology_cardiac = log10(0.5))
    session$elapse(1000)
    session$setInputs(physiologyTime = "30", physiologyApply = 1)
    session$setInputs(addedPlots = PLOT_ID_EVENTS)
    session$elapse(1000)
    expect_equal(eventTable()$Time, 30)
    # It said "The simulation could not be drawn. $ operator is invalid for
    # atomic vectors" in place of the plot, the Events panel included
    expect_null(plotMessage())
    drawn <- simulationPlotRetval()$plotResults
    expect_equal(drawn$Time[drawn$Wrap == PLOT_NAME_EVENTS], 30)
    expect_true("insulinRegular" %in% names(drugs()))
    expect_false(is.null(drugs()$insulinRegular$physiologyStepsSkipped))
    # The pointer on the label's middle, as the browser reports it
    hover <- list(x = 45, y = 0.87, panelvar1 = PLOT_NAME_EVENTS,
                  range = list(left = 100, right = 481))
    expect_match(xy_str(hover), "Physiology at 30 minutes: .*Cardiac output x0.5")
    hover$y <- 0.4
    expect_match(xy_str(hover), "Click to enter events")
  })
})

test_that("an event before the window drawn has no label to hover on (CodeRabbit, PR 1188)", {
  ET <- data.frame(Time = 50, Event = "Physiology",
                   Settings = physiologyEventEncode(c(cardiac = 0.5)), stringsAsFactors = FALSE)
  expect_false(is.null(physiologyEventHover(ET, 55, 120, label = 0.17)))
  expect_null(physiologyEventHover(ET, 65, 120, label = 0.17, minimum = 60))
  expect_false(is.null(physiologyEventHover(ET, 55, 120, label = 0.17, minimum = 50)))
})

test_that("every event under the pointer answers, and a label at the right edge is drawn leftwards (ChatGPT's round-5 audit, E-01, E-02)", {
  times <- c(30, 30.1, 30.2, 30.3, 30.4)
  ET <- data.frame(Time = times, Event = "Physiology",
                   Settings = vapply(c(0.5, 0.6, 0.7, 0.8, 0.9), function(x)
                     physiologyEventEncode(c(cardiac = x)), ""), stringsAsFactors = FALSE)
  # the first and the fifth share a row: both answer, in time order
  tip <- physiologyEventHover(ET, 31, 180, y = 0.875, label = 66 / 600)
  expect_identical(vapply(tip$events, function(e) e$time, 0), c(30, 30.4))
  expect_identical(tip$time, 30.4)
  expect_false(identical(tip$events[[1]]$text, tip$events[[2]]$text))
  # a label in the last quarter of the window ends at its time
  expect_identical(eventLabelFlipped(c(30, 134, 136, 170), 0, 180), c(FALSE, FALSE, TRUE, TRUE))
  late <- data.frame(Time = 170, Event = "Physiology",
                     Settings = physiologyEventEncode(c(cardiac = 0.5)), stringsAsFactors = FALSE)
  expect_false(is.null(physiologyEventHover(late, 160, 180, label = 0.11, minimum = 0)))
  expect_null(physiologyEventHover(late, 179, 180, label = 0.11, minimum = 0))
  # an event after the window drawn has no label
  after <- late; after$Time <- 185
  expect_null(physiologyEventHover(after, 175, 180, label = 0.11, minimum = 0))
})

test_that("the scripting entry point says why a drug keeps normal physiology through the events (Gemini's round-5 audit, E-05)", {
  DT <- data.frame(Drug = "phenytoin", Time = 0, Dose = 300, Units = "mg", stringsAsFactors = FALSE)
  ET <- data.frame(Time = 30, Event = "Physiology",
                   Settings = physiologyEventEncode(c(liver = 0.5)), stringsAsFactors = FALSE)
  out <- simulateDrugsWithCovariates(DT, ET, 70, 170, 50, "male", maximum = 120,
                                     plotRecovery = FALSE)
  expect_type(out$phenytoin$physiologyStepsSkipped, "character")
})

test_that("a parent rebuilt for its metabolite's estimate keeps the physiology events (Gemini's round-5 audit, E-05)", {
  DT <- data.frame(Drug = "codeine", Time = 0, Dose = 60, Units = "mg PO", stringsAsFactors = FALSE)
  pe <- physiologyEventsFrom(data.frame(Time = 30, Event = "Physiology",
                                        Settings = physiologyEventEncode(c(liver = 0.3)),
                                        stringsAsFactors = FALSE))
  dd <- getDrugDefaultsGlobal()
  args <- list(drugs = list(), drugDefaults = dd, doseTable = DT, age = 40, weight = 70,
               height = 170, sex = "male", physiologyEvents = pe)
  plain <- suppressMessages(do.call(recalculatePK, args))
  fitted <- suppressMessages(do.call(recalculatePK, c(args, list(
    individual = list(morphine = list(clearance = 1, volume = 1))))))
  expect_identical(fitted$codeine$physiologyStepsSkipped, plain$codeine$physiologyStepsSkipped)
  expect_identical(is.null(fitted$codeine[["physiologyEvents"]]), is.null(plain$codeine[["physiologyEvents"]]))
})

test_that("one Apply draws the plot once, and a gas-only table's PK does not follow it (Shafer, 2026-12-04)", {
  local_mocked_bindings(outputComments = function(...) {})
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  withr::defer(.sprglobals$config <- oldConfig)
  n <- new.env()
  n$plots <- 0L
  n$pks <- 0L
  realPlot <- simulationPlot
  realPK <- recalculatePK
  local_mocked_bindings(
    simulationPlot = function(...) { n$plots <- n$plots + 1L; realPlot(...) },
    recalculatePK = function(...) { n$pks <- n$pks + 1L; realPK(...) })
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = 60,
      minimum = 0, plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid",
      effectsiteLinetype = "solid", weight = 70, weightUnit = "1", height = 170,
      heightUnit = "1", age = 40, ageUnit = "1", sex = "male", showThreshold = FALSE,
      normalization = "none", typical = "Range", logY = FALSE, addedPlots = character(0),
      physiologyTime = "0")
    session$env$setDoseTable(
      data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = "0",
                 Dose = c("2", "2", "6.2"), Units = c("%", "L/min", "L/min (FGC)")),
      timeFormat("minutes", "relative"))
    session$elapse(1000)
    invisible(simulationPlotRetval())
    expect_null(plotMessage())
    n$plots <- 0L
    n$pks <- 0L
    # A staged temperature draws nothing
    session$setInputs(physiology_temperature = 32)
    session$elapse(1000)
    invisible(simulationPlotRetval())
    expect_equal(n$plots, 0L)
    session$setInputs(physiologyApply = 1)
    session$elapse(1000)
    invisible(simulationPlotRetval())
    expect_equal(n$plots, 1L)
    expect_equal(n$pks, 0L)
    expect_equal(bodyTemperature(), 32)
  })
})

test_that("a scenario's controls show the physiology in force at time 0", {
  session <- shiny::MockShinySession$new()
  sent <- list()
  unlockBinding("sendInputMessage", session)
  session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
  lockBinding("sendInputMessage", session)
  s <- helpScenarioById("desflurane-at-altitude")
  start <- physiologyEventInForce(physiologyEventsFrom(helpScenarioEventTable(s)), 0)
  expect_gt(start[["altitude"]], 0)
  applyHelpScenario(session, s, shiny::reactiveVal(doseTableInit), shiny::reactiveVal(eventTableInit))
  expect_equal(as.numeric(sent$physiology_altitude$value), start[["altitude"]])
  expect_equal(sent$physiologyTime$value, "0")
})

# A tube pulled back out of a bronchus while the patient was cold, before a
# window that starts warm: the agent the joining lung brought is counted in
# the window's liters (Devin's review of PR 1204)
test_that("a lung that joined while the patient was cold is counted in the window's liters", {
  ev <- rbind({ e <- gasEventTable(endobronchial = 1); e$Time <- 0; e },
              { e <- gasEventTable(endobronchial = 1, temperature = 32); e$Time <- 10; e },
              { e <- gasEventTable(temperature = 32); e$Time <- 20; e },
              { e <- gasEventTable(); e$Time <- 30; e })
  st <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60, physiologyEvents = ev)
  entries <- gasDrugEntries(st, gasDT, maximum = 60, age = 40)
  run <- viewerGasRun(entries$sevoflurane, 35, 60)
  b <- st$bodySteps$body
  k <- which(st$bodySteps$time == 20)
  dV <- b[[k]]$V_alveolar - b[[k - 1]]$V_alveolar
  rows <- which(abs(st$timeLine - 20) < 1e-9)
  pl <- st$state$sevoflurane[max(rows), 2]
  expect_gt(dV, 0)
  expect_equal(run$lungsJoined, dV * pl * gasMachineLitres(b[[k]]) / gasMachineLitres(b[[length(b)]]))
  expect_false(isTRUE(all.equal(gasMachineLitres(b[[k]]), gasMachineLitres(b[[length(b)]]))))
})

# A cooling at the window's very end: the engine's last row is after the step,
# so the last sample is drawn on the cold body's capacities and MAC
# (CodeRabbit on PR 1204)
test_that("a temperature step at the window's end is drawn on the body after it", {
  cold <- simulateGases(gasDT, weight = 70, age = 40, maximum = 60,
                        physiologyEvents = gasEventTable(temperature = 32))
  entries <- gasDrugEntries(cold, gasDT, maximum = 60, age = 40)
  run <- viewerGasRun(entries$sevoflurane, 0, 20)
  n <- length(run$t)
  expect_equal(run$t[[n]], 20 * 60)
  expect_false(is.null(run$tissueCapacity))
  expect_gt(run$tissueCapacity$fg[[n]], run$tissueCapacity$fg[[1]])
  expect_lt(run$macAt[[n]], run$macAt[[1]])
  # and the physiology line says so on the last frame (CodeRabbit on PR 1204)
  last <- run$physiologySteps[[length(run$physiologySteps)]]
  expect_equal(last$time, 20 * 60)
  expect_equal(last$temperature, 32)
})

# The stanpumpR side of Gemini's GasEngineR audit (round 7), G3-02: the
# panel left at time 0's settings, Apply at a later time undid an event in
# between, Apply recording every control
test_that("the panel follows the time typed beside Apply, unless its controls were moved", {
  local_mocked_bindings(outputComments = function(...) {})
  shownCalls <- list()
  local_mocked_bindings(physiologyControlsShow = function(session, settings, ieRatio = NULL)
    shownCalls[[length(shownCalls) + 1]] <<- checkPhysiologyEvent(settings))
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  withr::defer(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00",
                      maximum = "240", weight = 70, weightUnit = "1", height = 170,
                      heightUnit = "1", age = 40, ageUnit = "1", sex = "male",
                      physiologyTime = "0")
    tube <- c(endobronchial = 1, shunt = 0.5)
    eventTable(physiologyEventRecord(eventTable(), 20, tube)$table)
    session$elapse(700)
    shownCalls <<- list()
    # the controls untouched: at 25 minutes the panel shows the tube in force
    session$setInputs(physiologyTime = "25")
    session$elapse(700)
    expect_length(shownCalls, 1)
    expect_equal(shownCalls[[1]][["endobronchial"]], 1)
    expect_equal(shownCalls[[1]][["shunt"]], 0.5)
    # the browser shows it; back at 0 the panel shows normal again
    session$setInputs(endobronchialIntubation = TRUE, physiology_shunt = 50)
    shownCalls <<- list()
    session$setInputs(physiologyTime = "0")
    session$elapse(700)
    expect_length(shownCalls, 1)
    expect_equal(shownCalls[[1]][["endobronchial"]], 0)
    session$setInputs(endobronchialIntubation = FALSE, physiology_shunt = 10)
    # a control moved since: left as the user set it
    shownCalls <<- list()
    session$setInputs(physiology_temperature = 34, physiologyTime = "26")
    session$elapse(700)
    expect_length(shownCalls, 0)
  })
})

# An undosed metabolite's whole curve is what its parents formed, and a parent
# that forms a metabolite is itself held at normal physiology through the
# events (physiologyEventsBlocked() refuses a PK$metaboliteName).  So the
# metabolite is held there too: built through the events it carried stepped
# volumes beside concentrations that never stepped, and the Visualizer draws an
# amount as concentration x the volume in force (pkAt in viewerRun(), gated by
# viewerFollowsPhysiologyEvents()), so the drawn central amount stepped where
# the simulation never did.  Devin's review of PR 1357 (2026-12-17) reported it
# for desethylamiodarone, whose row of the physiology table that PR added; it
# was reproduced there AND found to be older than the PR, codeine's morphine
# having had a row all along and stepped 20.31 -> 10.16 L.
physiologyEventCardiacHalf <- function(at = 20 * 1440)
  physiologyEventsFrom(data.frame(Time = at, Event = "Physiology",
                                  Settings = physiologyEventEncode(c(cardiac = 0.5)),
                                  stringsAsFactors = FALSE))

physiologyEventResolve <- function(DT, events)
  suppressMessages(recalculatePK(
    drugs = list(), drugDefaults = getDrugDefaultsGlobal(), doseTable = DT,
    age = 65, weight = 78, height = 172, sex = "male", physiologyEvents = events))

test_that("an undosed metabolite is held at the physiology its parent was built at (Devin's review of PR 1357, 2026-12-17)", {
  events <- physiologyEventCardiacHalf()

  # The reported case: a row of the physiology table on both moieties.
  DT <- data.frame(Drug = "amiodarone", Time = 0, Dose = 400,
                   Units = "mg/day PO", stringsAsFactors = FALSE)
  drugs <- physiologyEventResolve(DT, events)
  parent <- drugs$amiodarone
  metab  <- drugs$desethylamiodarone
  # The parent cannot switch, because it forms a metabolite.
  expect_type(parent[["physiologyStepsSkipped"]], "character")
  expect_length(parent$PK, 1L)
  # So the metabolite does not either, and carries ONE set: before the fix it
  # had two, v1 stepping 3064 -> 1532 L (exactly the cardiac exponent of 1).
  expect_length(metab$PK, 1L)
  expect_type(metab[["physiologyStepsSkipped"]], "character")
  expect_false(viewerFollowsPhysiologyEvents(metab))
  # and that one set is the normal-physiology one, which is what formed the
  # concentrations the fold gives it.
  normal <- suppressMessages(recalculatePK(
    drugs = list(), drugDefaults = getDrugDefaultsGlobal(), doseTable = DT,
    age = 65, weight = 78, height = 172, sex = "male"))
  expect_equal(metab$PK[[1]]$v1, normal$desethylamiodarone$PK[[1]]$v1)
  expect_equal(metab$PK[[1]]$cl1, normal$desethylamiodarone$PK[[1]]$cl1)

  # Older than the PR: codeine's morphine has had a row all along.
  codeine <- physiologyEventResolve(
    data.frame(Drug = "codeine", Time = 0, Dose = 60, Units = "mg PO",
               stringsAsFactors = FALSE), events)
  expect_length(codeine$morphine$PK, 1L)
  expect_false(viewerFollowsPhysiologyEvents(codeine$morphine))

  # A metabolite with no row of its own keeps the reason it already gave, so
  # the Physiology panel's list reads as it did.
  enalapril <- physiologyEventResolve(
    data.frame(Drug = "enalapril", Time = 0, Dose = 10, Units = "mg PO",
               stringsAsFactors = FALSE), events)
  expect_identical(enalapril$enalaprilat[["physiologyStepsSkipped"]],
                   "the physiology sliders do not change it")
  expect_length(enalapril$enalaprilat$PK, 1L)
})

test_that("a metabolite given in its own right still follows the events (2026-12-17)", {
  # Dosed, its curve is its own simulation, which does step, so it keeps its
  # event sets: the hold above is only for a curve that came from a parent.
  drugs <- physiologyEventResolve(
    data.frame(Drug = c("codeine", "morphine"), Time = c(0, 0), Dose = c(60, 10),
               Units = c("mg PO", "mg"), stringsAsFactors = FALSE),
    physiologyEventCardiacHalf(at = 60))
  expect_length(drugs$morphine$PK, 2L)
  expect_null(drugs$morphine[["physiologyStepsSkipped"]])
  expect_true(viewerFollowsPhysiologyEvents(drugs$morphine))
  v1 <- vapply(drugs$morphine$PK, function(s) s$v1, numeric(1))
  expect_equal(unname(v1[2] / v1[1]), 0.5, tolerance = 1e-6)
})

test_that("the sliders alone still reach both moieties (2026-12-17)", {
  # The hold is on the EVENTS only.  With no event table the panel's sliders
  # scale the parent, its formation flux and the metabolite together, which is
  # what makes amiodarone's oral entry answer the sliders at all.
  DT <- data.frame(Drug = "amiodarone", Time = 0, Dose = 400,
                   Units = "mg/day PO", stringsAsFactors = FALSE)
  at <- function(p) suppressMessages(recalculatePK(
    drugs = list(), drugDefaults = getDrugDefaultsGlobal(), doseTable = DT,
    age = 65, weight = 78, height = 172, sex = "male", physiology = p))
  ph <- PHYSIOLOGY_DEFAULT
  ph[["cardiac"]] <- 0.5
  normal <- at(NULL)
  half   <- at(ph)
  expect_equal(half$amiodarone$PK[[1]]$v1 / normal$amiodarone$PK[[1]]$v1, 0.5,
               tolerance = 1e-6)
  expect_equal(half$desethylamiodarone$PK[[1]]$v1 /
                 normal$desethylamiodarone$PK[[1]]$v1, 0.5, tolerance = 1e-6)
  expect_null(half$desethylamiodarone[["physiologyStepsSkipped"]])
})
