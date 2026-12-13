# Suggest a schedule (R/tdm-schedule.R, R/tdm-schedule-server.R;
# docs/tdm-dose-schedule.md), phase 1: drugs linear in their dose,
# concentration targets, rate and scheduled units.  Drafted by Claude Code,
# 2026-12-11, at the request of Steven L. Shafer ("Start phase 1 of the dose
# schedule tool").

local_mocked_bindings(outputComments = function(...) {})

day <- MINS_PER_DAY
hour <- MINS_PER_HOUR
noEvents <- data.frame(Time = numeric(0), Event = character(0))

scheduleDrugs <- function(DT, individual = NULL, age = 60, antiseizureInteractions = FALSE) {
  recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = age, weight = 70, height = 170,
                sex = "male", individual = individual,
                antiseizureInteractions = antiseizureInteractions)
}
rows <- function(drug, time, dose, units)
  data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
band <- function(metric, value, lower, upper, after = NA_real_)
  list(metric = metric, value = value, lower = lower, upper = upper, after = after)

test_that("a rate schedule's curve is the closed form of the rows it writes", {
  DT <- rows("vancomycin", 0, 0, "mg/hr")
  drugs <- scheduleDrugs(DT)
  s <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg/hr", change = "day",
                   maintenance = day, target = band("curve", 20, 15, 25),
                   reachBy = 0.5 * day, holdTo = 4 * day)
  # One row per segment, each a rate from its time
  expect_equal(s$rows$Time, c(0, day))
  expect_equal(s$rows$Units, c("mg/hr", "mg/hr"))
  # The engine's curve against an independent solution of the rows: each a
  # constant-rate infusion from its time, superposed
  set <- drugs$vancomycin$PK$default
  at <- s$metric$Time
  rate <- s$rows$Dose / hour
  expected <- mammillaryReference(set, at, rate = rate[1], tStop = day) +
    ifelse(at > day, mammillaryReference(set, pmax(at - day, 0), rate = rate[2]), 0)
  expect_equal(s$metric$Value, expected, tolerance = 1e-6)
  # The sum of the segments is what the engine simulates
  expect_lt(s$linearGap, 1e-9)
  expect_gt(s$inBand, 0.95)
  # Below the band's bottom costs as much as above its top (Shafer,
  # 2026-12-12: "overdose and underdose are equally bad"). Given nothing, the
  # concentration is 0: every reading is 100% below the target, which the
  # squares count (the window's mean, 1, and the steady state's, 1), and 75%
  # below the bottom of 15 from the reach-by time on, which only the band's
  # bottom counts, at TDM_SCHEDULE_BAND_WEIGHT per reading over the readings
  # the band's top is spread across
  nPre <- sum(s$metric$Time < 0.5 * day)
  nWin <- sum(s$metric$Time >= 0.5 * day)
  nSteady <- as.numeric(is.finite(s$steady))
  Q <- function(D) colSums((s$quadratic$M %*% as.matrix(D) - s$quadratic$y)^2)
  expect_equal(Q(c(0, 0)), 1 + nSteady)
  expect_equal(s$objective(c(0, 0)) - Q(c(0, 0)),
               TDM_SCHEDULE_BAND_WEIGHT * 0.75^2 * (nWin + nSteady) / (nWin + nPre))
})

test_that("a single maintenance held long enough is the target times the clearance", {
  DT <- rows("vancomycin", 0, 0, "mg/hr")
  drugs <- scheduleDrugs(DT)
  cl <- drugs$vancomycin$PK$default$cl1                     # L/min
  s <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg/hr", change = "day",
                   maintenance = 0, target = band("curve", 20, NA, NA),
                   reachBy = 10 * day, holdTo = 14 * day)
  expect_equal(nrow(s$segments), 1)
  expect_equal(s$segments$Continuous, 20 * cl * hour, tolerance = 0.01)
})

test_that("the doses are rounded to the schedule closest to the target", {
  DT <- rows("amiodarone", 0, 0, "mg/day PO")
  s <- tdmSchedule("amiodarone", scheduleDrugs(DT), DT, noEvents, start = 0, units = "mg/day PO",
                   change = "week", maintenance = 8 * 7 * day, target = band("curve", 1.5, 1, 2.5),
                   reachBy = 21 * day, holdTo = 112 * day, step = 100, maxDose = 1600)
  expect_true(all(abs(s$segments$Dose / 100 - round(s$segments$Dose / 100)) < 1e-9))
  expect_true(all(s$segments$Dose <= 1600))
  # The amiodarone example of docs/tdm-dose-schedule.md: a loading dose, then
  # the maintenance once the peripheral volume has filled, every reading in
  # the band from day 21.  One change: each costs TDM_SCHEDULE_CHANGE_COST
  # (Steven L. Shafer, 2026-12-13: "Fewer changes would be the goal, because
  # future dose changes require more drug assays, which are expensive")
  expect_equal(s$rows$Dose, c(700, 400))
  expect_equal(s$rows$Time / (7 * day), c(0, 6))
  expect_equal(s$inBand, 1)
  expect_lt(s$highest, 1.7)
  expect_equal(s$steady, 1.707, tolerance = 1e-3)
  # Closer, by the rounding's measure, than the taper the squared change
  # penalty gave (800 for three weeks, then 700, 600 for two, 500, 400: four
  # changes), and than the first build's rounding in time order (900 for two
  # weeks, 800, 700, 600 for two, 500 for two, then 400)
  taper <- c(800, 800, 800, 700, 600, 600, 500, 400, 400)
  inOrder <- c(900, 900, 800, 700, 600, 600, 500, 500, 400)
  expect_lt(s$value, s$objective(taper))
  expect_lt(s$value, s$objective(inOrder))
  expect_equal(s$value, s$objective(s$segments$Dose))
  # Each change costs the same whatever its size: the objective is the fit's
  # measure plus the cost times the number of changes
  free <- with_mocked_bindings(s$objective(cbind(taper, inOrder, s$segments$Dose)),
                               TDM_SCHEDULE_CHANGE_COST = 0)
  expect_equal(unname(s$objective(cbind(taper, inOrder, s$segments$Dose)) - free),
               c(4, 5, 1) * TDM_SCHEDULE_CHANGE_COST)
  expect_equal(unname(tdmScheduleChanges(cbind(taper, inOrder, rep(400, 9),
                                               c(400, 400 * (1 + 1e-12), rep(400, 7))))),
               c(4, 5, 0, 0))
  # and shown to be the closest of all (no note says otherwise)
  expect_false(any(grepl("not shown to be the closest", s$notes)))
  # The Largest dose bounds the doses and nothing else: one no dose reaches
  # gives the same schedule as none (under the squared change penalty it
  # scaled the penalty, and 600 or 1600 gave different schedules)
  for (maxDose in c(NA, 800)) {
    other <- tdmSchedule("amiodarone", scheduleDrugs(DT), DT, noEvents, start = 0,
                         units = "mg/day PO", change = "week", maintenance = 8 * 7 * day,
                         target = band("curve", 1.5, 1, 2.5), reachBy = 21 * day,
                         holdTo = 112 * day, step = 100, maxDose = maxDose)
    expect_equal(other$rows, s$rows)
  }
})

test_that("the rounding finds the closest rounded schedule, and proves it", {
  # Against every schedule within three steps of the fit, on least-squares
  # problems built to be hard (neighboring segments' responses overlap, the
  # step coarse), half with a one-sided term as the band's are.  The first
  # pass alone (no quadratic bound) is not always the closest.
  # (300 of them: with 60, a search that pruned at 90% of the best so far,
  # and so could miss the closest, passed)
  set.seed(1)
  missedByFirstPass <- 0
  for (trial in 1:300) {
    K <- sample(2:6, 1)
    n <- 40
    A <- sapply(seq_len(K), function(k)
      exp(-abs(seq_len(n) / n * K - k + runif(1)) * runif(1, 0.2, 3)))
    target <- runif(n, 0.5, 1.5)
    w <- runif(1, 0, 0.5)
    oneSided <- trial %% 2 == 0
    objective <- function(D) {
      D <- as.matrix(D)
      r <- A %*% D - target
      colSums(r^2) + w * colSums(diff(D)^2) +
        if (oneSided) 10 * colSums(pmax(r - 0.2, 0)^2) else 0
    }
    quadratic <- list(M = rbind(A, sqrt(w) * diff(diag(K))), y = c(target, rep(0, K - 1)))
    fit <- pmax(qr.solve(quadratic$M, quadratic$y), 0)
    step <- runif(1, 0.1, 1)
    grid <- as.matrix(expand.grid(rep(list(-3:3), K)))
    closest <- min(objective(t(pmax(sweep(grid, 2, round(fit / step), "+"), 0)) * step))
    found <- tdmScheduleRoundClosest(fit, step, NA, objective, quadratic)
    expect_true(attr(found, "proven"))
    expect_lte(objective(as.numeric(found)), closest * (1 + 1e-9))
    firstPass <- tdmScheduleRoundClosest(fit, step, NA, objective)
    expect_false(attr(firstPass, "proven"))
    if (objective(as.numeric(firstPass)) > closest * (1 + 1e-9)) missedByFirstPass <- missedByFirstPass + 1
  }
  expect_gt(missedByFirstPass, 0)
  # Held at the largest dose's step, and no step leaves the doses as they are
  sumTo10 <- function(D) colSums(as.matrix(D))^0 * (colSums(as.matrix(D)) - 10)^2
  expect_equal(as.numeric(tdmScheduleRoundClosest(c(5, 5), 3, 4, sumTo10)), c(3, 3))
  expect_equal(as.numeric(tdmScheduleRoundClosest(c(5.2, 4.8), NA, NA, sumTo10)), c(5.2, 4.8))
  # Two doses that must sum to 10, on steps of 3: 9 or 12 are equally far,
  # and the first pass's nearest rounding (6, 6) is not the closest
  expect_equal(sum(tdmScheduleRoundClosest(c(5, 5), 3, NA, sumTo10)) %in% c(9, 12), TRUE)
})

test_that("with a fixed cost per change the rounding still finds the closest, and proves it", {
  # Steven L. Shafer, 2026-12-13: "Use a fixed cost per change in the
  # rounding search."  The cost is no quadratic, so the bound leaves it out
  # and the search adds it as it places each dose.  Without the squared
  # change penalty's rows the bound can be singular: two segments that the
  # readings see only through one shared exponential (amiodarone's weeks
  # before the window) have proportional columns, and only each dose's cap
  # (no dose may alone push the readings past the best value) holds them.
  set.seed(2)
  for (trial in 1:120) {
    K <- sample(2:5, 1)
    n <- 40
    A <- sapply(seq_len(K), function(k)
      exp(-abs(seq_len(n) / n * K - k + runif(1)) * runif(1, 0.2, 3)))
    # half the problems: the first two columns proportional, as the early
    # weeks' are
    if (trial %% 2 == 0) A[, 1] <- A[, 2] * runif(1, 0.5, 2)
    target <- runif(n, 0.5, 1.5)
    cost <- runif(1, 0.01, 0.5)
    objective <- function(D) {
      D <- as.matrix(D)
      colSums((A %*% D - target)^2) + cost * tdmScheduleChanges(D)
    }
    # The cap, computed here on its own: each reading is at least what one
    # dose alone gives it (A >= 0, doses >= 0)
    limit <- function(B) vapply(seq_len(K), function(k) {
      f <- function(d) sum(pmax(A[, k] * d - target, 0)^2) - B
      stats::uniroot(f, c(0, 1e6), extendInt = "upX")$root
    }, numeric(1))
    quadratic <- list(M = A, y = target, limit = limit)
    fit <- pmax(drop(solve(crossprod(A) + diag(1e-9, K), crossprod(A, target))), 0)
    step <- runif(1, 0.2, 1)
    centre <- pmin(round(fit / step), 20)
    grid <- as.matrix(expand.grid(rep(list(-3:3), K)))
    closest <- min(objective(t(pmax(sweep(grid, 2, centre, "+"), 0)) * step))
    found <- tdmScheduleRoundClosest(fit, step, NA, objective, quadratic, changeCost = cost)
    expect_true(attr(found, "proven"))
    expect_lte(objective(as.numeric(found)), closest * (1 + 1e-9))
  }
  # Without a cap, a segment the bound cannot see is no proof.  Two doses
  # whose responses are proportional, d1 + 2 d2 = 4 exactly: (2, 1), (0, 2) or
  # (4, 0), each with a change, and no constant schedule does
  A <- cbind(c(1, 1), c(2, 2))
  objective <- function(D) colSums((A %*% as.matrix(D) - c(4, 4))^2) +
    0.1 * tdmScheduleChanges(D)
  out <- tdmScheduleRoundClosest(c(1.3, 1.3), 1, NA, objective, list(M = A, y = c(4, 4)),
                                 changeCost = 0.1)
  expect_false(attr(out, "proven"))
  expect_equal(objective(as.numeric(out)), 0.1)
  # With one, it is: each reading is at least a single dose's response, so
  # 2 (d1 - 4)^2 and 2 (2 d2 - 4)^2 are each below any closer value
  capped <- list(M = A, y = c(4, 4), limit = function(B) c(4, 2) + sqrt(B / 2))
  out <- tdmScheduleRoundClosest(c(1.3, 1.3), 1, NA, objective, capped, changeCost = 0.1)
  expect_true(attr(out, "proven"))
  expect_equal(objective(as.numeric(out)), 0.1)
})

test_that("after a level the schedule starts from the doses given, which it keeps", {
  given <- rows("amiodarone", c(0, 14, 28, 56) * day, c(1200, 800, 600, 400), "mg/day PO")
  drugs <- scheduleDrugs(given, individual = list(amiodarone = list(clearance = 0.6, volume = 1)))
  # the label's regimen, continued in this patient, climbs out of the band
  s <- tdmSchedule("amiodarone", drugs, given, noEvents, start = 28 * day, units = "mg/day PO",
                   change = "week", maintenance = 84 * day, target = band("curve", 1.5, 1, 2.5),
                   reachBy = 35 * day, holdTo = 140 * day, step = 100, maxDose = 1600,
                   notBefore = 28 * day)
  # 200 mg/day throughout.  Under the squared change penalty it was 200 with
  # one week of 300, a little closer to the target, which is not worth the
  # two changes, each costing an assay (Steven L. Shafer, 2026-12-13)
  expect_equal(s$rows, rows("amiodarone", 28 * day, 200, "mg/day PO"))
  oneWeek <- rep(200, nrow(s$segments))
  oneWeek[3] <- 300
  expect_lt(s$value, s$objective(oneWeek))
  free <- with_mocked_bindings(s$objective(cbind(oneWeek, s$segments$Dose)),
                               TDM_SCHEDULE_CHANGE_COST = 0)
  expect_lt(free[1], free[2])
  # The closest of every schedule within one step beyond the steps either side
  # of the fit (262,144 of them)
  x <- s$segments$Continuous / 100
  grid <- as.matrix(expand.grid(lapply(seq_along(x), function(k) max(floor(x[k]) - 1, 0):(ceiling(x[k]) + 1))))
  values <- unlist(lapply(split(seq_len(nrow(grid)), ceiling(seq_len(nrow(grid)) / 4096)),
                          function(i) s$objective(t(grid[i, , drop = FALSE]) * 100)))
  expect_equal(s$value, min(values))
  # The rows at or after the start are the plan it replaces: two here
  expect_equal(s$removed, 2L)
  expect_equal(s$inBand, 1)
  # The rounding's proof rests on its bound never being more than the
  # objective, for any schedule
  Q <- function(D) colSums((s$quadratic$M %*% as.matrix(D) - s$quadratic$y)^2)
  D <- cbind(matrix(runif(9 * 200, 0, 800), 9), 0, 1600)
  expect_true(all(s$objective(D) >= Q(D) - 1e-12))
  # and on each dose's cap: a schedule with any dose above its cap for a value
  # is no closer than that value
  B <- 2 * s$value
  cap <- s$quadratic$limit(B)
  expect_true(all(is.finite(cap)))
  D <- matrix(runif(9 * 20000, 0, 2 * max(cap)), 9)
  over <- colSums(D > cap) > 0
  expect_true(any(over))
  expect_true(all(s$objective(D[, over, drop = FALSE]) >= B))
  # It may not start before the last level, whose fit used the doses before it
  expect_error(tdmSchedule("amiodarone", drugs, given, noEvents, start = 21 * day,
                           units = "mg/day PO", change = "week", maintenance = 84 * day,
                           target = band("curve", 1.5, 1, 2.5), reachBy = 35 * day,
                           holdTo = 140 * day, notBefore = 28 * day),
               "last measured level", class = "tdmScheduleRefused")
})

test_that("a schedule in another unit stops what runs at the start, unless it replaces it", {
  # bid to an infusion: the infusion does not end the schedule, so a stop
  given <- rows("vancomycin", 0, 1000, "mg bid")
  s <- tdmSchedule("vancomycin", scheduleDrugs(given), given, noEvents, start = day,
                   units = "mg/hr", change = "day", maintenance = 2 * day,
                   target = band("curve", 20, 15, 25), reachBy = 1.5 * day, holdTo = 5 * day,
                   step = 5)
  expect_equal(s$rows$Units[1], "mg bid")
  expect_equal(s$rows$Dose[1], 0)
  expect_equal(s$rows$Time[1], day)
  expect_true(all(s$rows$Units[-1] == "mg/hr"))
  expect_lt(s$linearGap, 1e-9)

  # an infusion to bid: the rate is stopped
  given <- rows("vancomycin", 0, 80, "mg/hr")
  s <- tdmSchedule("vancomycin", scheduleDrugs(given), given, noEvents, start = day,
                   units = "mg bid", change = "day", maintenance = 2 * day,
                   target = band("trough", 15, 10, 20), reachBy = 2 * day, holdTo = 6 * day,
                   step = 250)
  expect_equal(s$rows[1, c("Dose", "Units")], data.frame(Dose = 0, Units = "mg/hr"))

  # bid to qd on the oral route: the qd row ends the regimen, so no stop
  given <- rows("lamotrigine", 0, 100, "mg PO bid")
  s <- tdmSchedule("lamotrigine", scheduleDrugs(given), given, noEvents, start = 7 * day,
                   units = "mg PO qd", change = "week", maintenance = 14 * day,
                   target = band("after", 8, 3, 15, after = 12 * hour), reachBy = 14 * day,
                   holdTo = 28 * day, step = 25)
  expect_true(all(s$rows$Units == "mg PO qd"))
  expect_lt(s$linearGap, 1e-9)
})

test_that("a trough and an average target are read where the design says", {
  doses <- c(0, 720, 1440, 2160)
  trough <- tdmScheduleMetricRows("trough", NA, doses, 0, 2000)
  expect_equal(trough$time, c(720, 1440) - TDM_SCHEDULE_TROUGH_OFFSET)
  after <- tdmScheduleMetricRows("after", 4 * hour, doses, 0, 2160)
  expect_equal(after$time, doses[-4] + 4 * hour)
  # 12 h after a bid dose is the next trough, read before the next dose
  late <- tdmScheduleMetricRows("after", 12 * hour, doses, 0, 2160)
  expect_equal(late$time, doses[-1] - TDM_SCHEDULE_TROUGH_OFFSET)
  average <- tdmScheduleMetricRows("average", NA, doses, 0, 2160)
  expect_equal(length(average$when), 3)
  expect_equal(sum(average$w[average$i == 1]), 1)
  # A rate unit reads every metric as the concentration itself
  rate <- tdmScheduleMetricRows("trough", NA, NULL, 0, 240)
  expect_equal(length(rate$time), TDM_SCHEDULE_CURVE_POINTS)

  # The therapeutic ranges' sampling times, as metrics
  metricOf <- function(drug) tdmScheduleMetricFromSampling(therapeuticRange(drug)$sampling)
  expect_equal(metricOf("tacrolimus")$metric, "trough")
  expect_equal(metricOf("cyclosporine")$metric, "trough")
  expect_equal(metricOf("digoxin")$metric, "trough")
  expect_equal(metricOf("theophylline")$metric, "average")
  expect_equal(metricOf("amiodarone")$metric, "curve")
  expect_equal(metricOf("lamotrigine"), list(metric = "after", after = 12 * hour))

  # A theophylline average at steady state
  given <- rows("theophylline", 0, 300, "mg PO bid")
  s <- tdmSchedule("theophylline", scheduleDrugs(given), given, noEvents, start = 2 * day,
                   units = "mg PO bid", change = "day", maintenance = 5 * day,
                   target = band("average", 12.5, 10, 15), reachBy = 3 * day, holdTo = 10 * day)
  expect_equal(s$inBand, 1)
  late <- s$metric$Time >= 6 * day
  expect_equal(mean(s$metric$Value[late]), 12.5, tolerance = 0.02)
})

test_that("phase 1 refuses what it cannot schedule, and says why", {
  refused <- function(expr, pattern) expect_error(expr, pattern, class = "tdmScheduleRefused")
  # saturable elimination and the INR, before anything is simulated
  given <- rows("phenytoin", 0, 100, "mg PO tid")
  refused(tdmSchedule("phenytoin", scheduleDrugs(given), given, noEvents, start = day,
                      units = "mg PO tid", change = "week", maintenance = 7 * day,
                      target = band("trough", 15, 10, 20), reachBy = 7 * day, holdTo = 14 * day),
          "saturates")
  given <- rows("warfarin", 0, 5, "mg PO qd")
  refused(tdmSchedule("warfarin", scheduleDrugs(given), given, noEvents, start = day,
                      units = "mg PO qd", change = "week", maintenance = 7 * day,
                      target = band("curve", 2.5, 2, 3), reachBy = 7 * day, holdTo = 14 * day),
          "INR")
  # carbamazepine induces its own clearance with the interactions on: the
  # engine's simulation and the sum of the segments disagree
  given <- rows("carbamazepine", 0, 200, "mg PO bid")
  on <- scheduleDrugs(given, antiseizureInteractions = TRUE)
  refused(tdmSchedule("carbamazepine", on, given, noEvents, start = 7 * day, units = "mg PO bid",
                      change = "week", maintenance = 14 * day,
                      target = band("after", 8, 4, 12, after = 12 * hour), reachBy = 14 * day,
                      holdTo = 28 * day, antiseizureInteractions = TRUE),
          "not in\\s+proportion")
  off <- tdmSchedule("carbamazepine", scheduleDrugs(given), given, noEvents, start = 7 * day,
                     units = "mg PO bid", change = "week", maintenance = 14 * day,
                     target = band("after", 8, 4, 12, after = 12 * hour), reachBy = 14 * day,
                     holdTo = 28 * day)
  expect_lt(off$linearGap, 1e-9)

  given <- rows("vancomycin", 0, 1000, "mg bid")
  drugs <- scheduleDrugs(given)
  base <- function(...) {
    args <- utils::modifyList(list(drug = "vancomycin", drugs = drugs, DT = given, ET = noEvents,
                                   start = day, units = "mg bid", change = "day",
                                   maintenance = 2 * day, target = band("trough", 15, 10, 20),
                                   reachBy = 2 * day, holdTo = 5 * day), list(...))
    do.call(tdmSchedule, args)
  }
  refused(base(units = "mg PO"), "Choose a unit")
  refused(base(target = band("trough", NA, 10, 20)), "target above 0")
  refused(base(target = band("trough", 30, 10, 20)), "top must be at or above")
  refused(base(maintenance = 6 * day), "maintenance must start by")
  # The maintenance of a repeated dose starts at one of its doses
  refused(base(start = day + 60), "maintenance must start at a dose")
  refused(base(change = "dose", units = "mg/hr"), "every dose")
  refused(base(timeLimit = 0), "within 0 seconds")
})

test_that("the dialog's defaults follow the drug, its levels and its range", {
  given <- rows("tacrolimus", 0, 3, "mg PO bid")
  drugs <- scheduleDrugs(given)
  d <- tdmScheduleDefaults("tacrolimus", drugs$tacrolimus, given, levels = 80 * hour,
                           drugDefaults = getDrugDefaultsGlobal(), plotMaximum = 7 * day)
  # From the next dose after the last level, in the drug's own unit, daily
  expect_equal(d$start, 84 * hour)
  expect_equal(d$units, "mg PO bid")
  expect_equal(d$change, "day")
  expect_equal(d$target[c("metric", "value", "lower", "upper")],
               list(metric = "trough", value = 7.5, lower = 4, upper = 11))
  expect_equal(d$step, 0.25)

  given <- rows("amiodarone", 0, 400, "mg/day PO")
  drugs <- scheduleDrugs(given)
  d <- tdmScheduleDefaults("amiodarone", drugs$amiodarone, given, levels = numeric(0),
                           drugDefaults = getDrugDefaultsGlobal(), plotMaximum = 112 * day)
  expect_equal(d$change, "week")
  expect_equal(d$target$value, 1.5)
  expect_true(is.na(d$lastLevel))

  # The step is from the dose in force at the start, not the loading dose: a
  # step from 1200 mg/day (250) rounded a taper from 600 into 250, 500, 250
  given <- rows("amiodarone", c(0, 14, 28, 56) * day, c(1200, 800, 600, 400), "mg/day PO")
  d <- tdmScheduleDefaults("amiodarone", scheduleDrugs(given)$amiodarone, given,
                           levels = 28 * day, drugDefaults = getDrugDefaultsGlobal(),
                           plotMaximum = 112 * day)
  expect_equal(d$start, 28 * day)
  expect_equal(d$step, 25)
  # With nothing given by the start, the latest dose in the unit
  d <- tdmScheduleDefaults("amiodarone", scheduleDrugs(given)$amiodarone, given[2:4, ],
                           levels = 7 * day, drugDefaults = getDrugDefaultsGlobal(),
                           plotMaximum = 112 * day)
  expect_equal(d$step, 25)

  # A drug with no therapeutic range drawn has no default target
  given <- rows("vancomycin", 0, 1000, "mg bid")
  d <- tdmScheduleDefaults("vancomycin", scheduleDrugs(given)$vancomycin, given, 600,
                           getDrugDefaultsGlobal(), 4 * day)
  expect_true(is.na(d$target$value))
  expect_equal(d$start, 720)
})

test_that("Apply keeps the rows before the start, replaces the rest, and keeps a blank row", {
  # The rows of vancomycin at 24 and 36 hours are the plan the schedule
  # replaces (the one at the start included); propofol's are not touched
  dt <- data.frame(Drug = c("vancomycin", "vancomycin", "propofol", "vancomycin", "vancomycin", ""),
                   Time = c("0", "12", "30", "24", "36", ""),
                   Dose = c("1000", "1000", "100", "750", "500", ""),
                   Units = c("mg bid", "mg bid", "mg", "mg bid", "mg bid", ""),
                   stringsAsFactors = FALSE)
  schedule <- rows("vancomycin", c(24, 48) * hour, c(1250, 1000), "mg bid")
  out <- tdmScheduleWrite(dt, "vancomycin", 24 * hour, schedule,
                          timeFormat("hours", "relative"), REFERENCE_TIME_NONE)
  expect_equal(out$Drug, c("vancomycin", "vancomycin", "propofol", "vancomycin", "vancomycin", ""))
  expect_equal(out$Time, c("0", "12", "30", "24", "48", ""))
  expect_equal(out$Dose[4:5], c("1250", "1000"))
})

test_that("the next level is suggested at the target's own readings, by the sample rule", {
  # Readings of the metric, and a schedule whose dose changes at 200 minutes:
  # the last reading at least half the first segment (100 minutes, less than
  # a day) before the change
  result <- list(metric = data.frame(Time = c(60, 120, 180, 240), Value = c(1, 2, 2.8, 2.95)),
                 rows = rows("d", c(0, 200), c(10, 5), "mg/hr"), steady = 3)
  n <- tdmScheduleNextLevel(result, "mg/hr", 0)
  expect_equal(n[c("time", "value", "rule", "change", "dose")],
               list(time = 60, value = 1, rule = "beforeChange", change = 200, dose = 10))
  # A stop in another unit is not a change of the schedule's dose
  stopped <- result
  stopped$rows <- rbind(rows("d", 0, 0, "mg bid"), rows("d", 0, 10, "mg/hr"))
  # One maintenance dose: the first reading 90% of the way from the first
  # reading (1) to the steady state (3), i.e. within 0.2 of it
  expect_equal(tdmScheduleNextLevel(stopped, "mg/hr", 0)[c("time", "rule")],
               list(time = 180, rule = "steady"))
  # Not there by the hold-to time, or no steady state judged: the last reading
  far <- stopped
  far$steady <- 10
  expect_equal(tdmScheduleNextLevel(far, "mg/hr", 0)[c("time", "rule")],
               list(time = 240, rule = "holdTo"))
  far$steady <- NA_real_
  expect_equal(tdmScheduleNextLevel(far, "mg/hr", 0)$time, 240)
  # Never at or before the start
  expect_null(tdmScheduleNextLevel(result, "mg/hr", 240))
  # A change a few days after the start: a day before it
  week <- list(metric = data.frame(Time = (1:20) * 720, Value = 1), steady = 1,
               rows = rows("d", c(0, 7 * day), c(10, 5), "mg/day PO"))
  expect_equal(tdmScheduleNextLevel(week, "mg/day PO", 0)$time, 6 * day)

  # Amiodarone's schedule from the start (700 for six weeks, then 400): a
  # target read at any time, so exactly a day before the dose changes on day
  # 42, the engine's curve there
  DT <- rows("amiodarone", 0, 0, "mg/day PO")
  s <- tdmSchedule("amiodarone", scheduleDrugs(DT), DT, noEvents, start = 0, units = "mg/day PO",
                   change = "week", maintenance = 8 * 7 * day, target = band("curve", 1.5, 1, 2.5),
                   reachBy = 21 * day, holdTo = 112 * day, step = 100, maxDose = 1600)
  n <- tdmScheduleNextLevel(s, "mg/day PO", 0, "curve", day)
  expect_equal(n[c("time", "rule", "change", "dose")],
               list(time = 41 * day, rule = "beforeChange", change = 42 * day, dose = 700))
  expect_equal(n$value, approx(s$curve$Time, s$curve$Concentration, 41 * day, ties = "ordered")$y)
  # A target read at any time, one maintenance dose: the 90% reading rounded
  # up to the plot's unit, never past the last reading
  any <- list(metric = data.frame(Time = c(0.3, 0.6, 0.9, 1.2) * day, Value = c(1, 2, 2.85, 2.95)),
              curve = data.frame(Time = c(0, 2) * day, Concentration = c(0, 4)),
              rows = rows("d", 0, 10, "mg/hr"), steady = 3)
  n <- tdmScheduleNextLevel(any, "mg/hr", 0, "curve", day)
  expect_equal(n[c("time", "value", "rule")], list(time = day, value = 2, rule = "steady"))
  expect_equal(tdmScheduleNextLevel(any, "mg/hr", 0, "curve", 2 * day)$time, 1.2 * day)

  # In words: a trough is just before the dose (the reading is a minute before it)
  text <- tdmScheduleNextLevelText(list(time = 719, value = 12.34, rule = "beforeChange",
                                        change = 1440, dose = 750),
                                   list(metric = "trough"), timeFormat("hours", "relative"),
                                   NULL, "mg/L", "mg bid")
  expect_match(text, "just before the dose at 12;")
  expect_match(text, "before the dose changes at 24")
  expect_match(text, "near the end of 750 mg bid")
  expect_match(text, "predicts 12.3 mg/L")
})

test_that("the dialog suggests a schedule and Apply writes it", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  inputs <- list(
    timeUnits = "days", timeMode = "relative", referenceTime = "08:00", maximum = "10080",
    plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 60, ageUnit = "1",
    sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE
  )
  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    dt <- doseTableInit
    dt[1, ] <- list("vancomycin", "0", "1000", "mg bid")
    dt[2:6, ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("days", "relative"))
    session$flushReact()

    session$setInputs(tdmScheduleOpen = 1)
    session$setInputs(tdmScheduleDrug = "vancomycin")
    expect_match(as.character(output$tdmScheduleForm$html), "model&#39;s typical patient|model's typical patient")
    session$setInputs(tdmScheduleStart = "0.5", tdmScheduleUnits = "mg bid",
                      tdmScheduleChange = "day", tdmScheduleMaintenance = "1",
                      tdmScheduleMetric = "trough", tdmScheduleAfter = "",
                      tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "1.5", tdmScheduleHoldTo = "4",
                      tdmScheduleStep = "250", tdmScheduleMax = "")
    session$setInputs(tdmScheduleSuggest = 1)
    expect_false(is.null(output$tdmScheduleResult))
    expect_match(as.character(output$tdmScheduleResult$html), "From 0.5: ")
    # The next level is offered, not given: nothing until it is asked for
    expect_null(output$tdmScheduleNextLevelText)
    session$setInputs(tdmScheduleNextLevel = TRUE)
    text <- as.character(output$tdmScheduleNextLevelText$html)
    expect_match(text, "Next level: a trough, just before the dose at")
    expect_match(text, "The schedule predicts")
    session$setInputs(tdmScheduleNextLevel = FALSE)
    expect_null(output$tdmScheduleNextLevelText)

    # An entry edited after Suggest: Apply writes nothing, and asks again
    before <- doseTable()
    session$setInputs(tdmScheduleTarget = "18")
    session$setInputs(tdmScheduleApply = 1)
    expect_identical(doseTable(), before)
    expect_null(output$tdmScheduleResult)
    session$setInputs(tdmScheduleTarget = "15")
    session$setInputs(tdmScheduleSuggest = 2)

    session$setInputs(tdmScheduleApply = 2)
    written <- doseTable()
    written <- written[nzchar(written$Drug), ]
    # The dose at 0 is kept; the schedule starts at half a day
    expect_equal(written$Time[1], "0")
    expect_equal(written$Dose[1], "1000")
    expect_true(all(written$Units == "mg bid"))
    expect_equal(written$Time[2], "0.5")
    expect_true(all(as.numeric(written$Dose[-1]) %% 250 == 0))
  })
})
