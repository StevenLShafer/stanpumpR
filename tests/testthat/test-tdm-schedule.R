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
  # A cost of a 2% miss buys a second change: 800, then 600 from week 4
  cheap <- tdmSchedule("amiodarone", scheduleDrugs(DT), DT, noEvents, start = 0,
                       units = "mg/day PO", change = "week", maintenance = 8 * 7 * day,
                       target = band("curve", 1.5, 1, 2.5), reachBy = 21 * day,
                       holdTo = 112 * day, step = 100, maxDose = 1600, changeCost = 0.02^2)
  expect_equal(cheap$rows$Dose, c(800, 600, 400))
  expect_equal(cheap$rows$Time / (7 * day), c(0, 4, 6))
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
  schedules <- cbind(taper, inOrder, s$segments$Dose)
  expect_equal(unname(s$objective(schedules) - cheap$objective(schedules)),
               c(4, 5, 1) * (TDM_SCHEDULE_CHANGE_COST - 0.02^2))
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

test_that("the rounding takes fewer readings than segments", {
  # A trough, or an interval's area, is read once for each dose, and with a
  # level drawn at every dose there is a segment for each: the bound then has
  # fewer rows than segments.  Its triangle had no row for the last of them
  # and the search stopped on R's own error (found 2026-12-27 with vancomycin
  # twice a day to an area over 24 hours, on the dialog's defaults).  Against
  # every schedule on the step that the caps allow.
  set.seed(3)
  for (trial in 1:60) {
    K <- sample(3:4, 1)
    n <- sample(seq_len(K - 1), 1)
    A <- matrix(runif(n * K, 0.8, 1.6), n, K)
    target <- runif(n, 2, 5)
    cost <- runif(1, 0.01, 0.3)
    objective <- function(D) {
      D <- as.matrix(D)
      colSums((A %*% D - target)^2) + cost * tdmScheduleChanges(D)
    }
    limit <- function(B) vapply(seq_len(K), function(k) {
      f <- function(d) sum(pmax(A[, k] * d - target, 0)^2) - B
      stats::uniroot(f, c(0, 1e6), extendInt = "upX")$root
    }, numeric(1))
    quadratic <- list(M = A, y = target, limit = limit)
    expect_lt(nrow(quadratic$M), K)
    fit <- pmax(drop(solve(crossprod(A) + diag(1e-6, K), crossprod(A, target))), 0)
    step <- runif(1, 0.8, 1.5)
    found <- tdmScheduleRoundClosest(fit, step, NA, objective, quadratic, changeCost = cost)
    expect_true(attr(found, "proven"))
    # no dose can pass the cap of a schedule as close as a constant one
    constant <- min(objective(t(matrix(rep(0:12, K), ncol = K)) * step))
    top <- ceiling(max(limit(constant)) / step)
    all <- t(as.matrix(expand.grid(rep(list(0:top), K)))) * step
    expect_lte(objective(as.numeric(found)), min(objective(all)) * (1 + 1e-9) + 1e-12)
  }
  # One reading, three segments, nothing charged for a change.  Doses that
  # sum to 6 are exact, which is its own proof: nothing can be closer.
  A <- matrix(1, 1, 3)
  exact <- function(D) colSums((A %*% as.matrix(D) - 6)^2)
  out <- tdmScheduleRoundClosest(c(2.2, 2.2, 2.2), 1, NA, exact, list(M = A, y = 6))
  expect_equal(sum(out), 6)
  expect_true(attr(out, "proven"))
  # To sum to 6.5 on whole steps, 6 and 7 are equally close and neither is
  # exact: with a cap on each dose that is proven, and with none the search
  # says it is not, as for any segment the bound cannot see
  between <- function(D) colSums((A %*% as.matrix(D) - 6.5)^2)
  capped <- list(M = A, y = 6.5, limit = function(B) rep(6.5 + sqrt(B), 3))
  out <- tdmScheduleRoundClosest(c(2.2, 2.2, 2.2), 1, NA, between, capped)
  expect_equal(between(as.numeric(out)), 0.25)
  expect_true(attr(out, "proven"))
  out <- tdmScheduleRoundClosest(c(2.2, 2.2, 2.2), 1, NA, between, list(M = A, y = 6.5))
  expect_equal(between(as.numeric(out)), 0.25)
  expect_false(attr(out, "proven"))
})

test_that("a slider sets the cost of a change, from fewer changes to closer to the target", {
  # Steven L. Shafer, 2026-12-14: "clinicians would welcome the choice
  # between simpler schedule (everyone's preference) and target precision".
  # Each position is a steady miss whose square a change must outweigh,
  # from the fewest changes on; the default is TDM_SCHEDULE_CHANGE_COST
  misses <- TDM_SCHEDULE_CHANGE_MISSES
  expect_true(all(diff(misses) < 0) && all(misses > 0))
  default <- tdmScheduleMissIndex(TDM_SCHEDULE_CHANGE_COST)
  expect_equal(tdmScheduleMissCost(default), TDM_SCHEDULE_CHANGE_COST)
  expect_equal(tdmScheduleMissLabel(misses[default + 1]), "5%")
  expect_equal(tdmScheduleMissLabel(c(0.2, 0.07, 0.01)), c("20%", "7%", "1%"))
  expect_equal(tdmScheduleMissCost(0), misses[1]^2)
  expect_equal(tdmScheduleMissCost("3"), misses[4]^2)
  # The browser's value is untrusted: a position the slider does not have
  for (bad in list(-1, length(misses), 1.5, "a", NA, NULL, c(1, 2), list(1)))
    expect_true(is.na(tdmScheduleMissCost(bad)))
  expect_equal(tdmScheduleMissIndex(NA), default)

  DT <- rows("amiodarone", 0, 0, "mg/day PO")
  drugs <- scheduleDrugs(DT)
  at <- function(cost, step = 100)
    tdmSchedule("amiodarone", drugs, DT, noEvents, start = 0, units = "mg/day PO",
                change = "week", maintenance = 8 * 7 * day, target = band("curve", 1.5, 1, 2.5),
                reachBy = 21 * day, holdTo = 112 * day, step = step, maxDose = 1600,
                changeCost = cost)
  changes <- function(s) unname(tdmScheduleChanges(matrix(s$segments$Dose, ncol = 1)))
  # The fit's own measure, without the changes' cost
  miss <- function(s, cost) s$value - cost * changes(s)
  # Toward the target, never fewer changes and never a larger miss, each
  # schedule proven the closest at its own cost
  runs <- lapply(misses^2, at)
  n <- vapply(runs, changes, numeric(1))
  m <- mapply(miss, runs, misses^2)
  expect_true(all(diff(n) >= 0))
  expect_true(all(diff(m) <= 1e-12))
  expect_equal(n[c(1, length(n))], c(1, 5))
  expect_false(any(grepl("not shown to be the closest", unlist(lapply(runs, `[[`, "notes")))))
  # On a step of 50 mg/day a cost of 3% prunes too little to finish alone,
  # and the search stopped with 850, 600 and 500 mg/day, three changes,
  # where the schedule 5% gives (two) is closer by 3%'s own measure.  Run
  # again from the larger costs' schedules, it finds that one, and proves it
  five <- at(0.05^2, step = 50)
  three <- at(0.03^2, step = 50)
  expect_lte(three$value, three$objective(five$segments$Dose) + 1e-12)
  expect_equal(three$segments$Dose, five$segments$Dose)
  expect_false(any(grepl("not shown to be the closest", three$notes)))

  # It acts on the rounding alone: with no step it changes nothing, and says
  # so where it was moved
  plain <- at(TDM_SCHEDULE_CHANGE_COST, step = NA)
  moved <- at(0.2^2, step = NA)
  expect_equal(moved$segments, plain$segments)
  expect_true(any(grepl("does nothing: give a dose step", moved$notes)))
  expect_false(any(grepl("does nothing: give a dose step", plain$notes)))
  # A cost that is not a number of 0 or more is refused
  for (bad in list(-0.01, NA_real_, Inf, "0.01", c(0.01, 0.02)))
    expect_error(at(bad), class = "tdmScheduleRefused")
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
  both <- cbind(oneWeek, s$segments$Dose)
  free <- s$objective(both) - TDM_SCHEDULE_CHANGE_COST * tdmScheduleChanges(both)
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

test_that("a steady-state AUC24 target is 24x the interval average and hits daily dose / clearance", {
  # The auc24 metric rows are the "average" rows with every weight scaled by
  # the hours in a day (R/tdm-schedule.R): the value is then an area, mg*h/L
  doses <- c(0, 720, 1440, 2160)
  a <- tdmScheduleMetricRows("average", NA, doses, from = 0, to = 2160)
  d <- tdmScheduleMetricRows("auc24",   NA, doses, from = 0, to = 2160)
  expect_equal(d$time, a$time)
  expect_equal(d$when, a$when)
  expect_equal(d$w, a$w * HOURS_PER_DAY)

  # A maintenance regimen, not a course: vancomycin to an AUC24 of 500 mg*h/L
  # (Rybak 2020's 400-600).  At steady state AUC24 = daily dose / (CL in L/min
  # * 60), whatever the number of compartments, so the suggested maintenance's
  # own AUC24 matches that identity and sits in the band.
  DT <- rows("vancomycin", 0, 1000, "mg bid")
  drugs <- scheduleDrugs(DT)
  cl <- drugs$vancomycin$PK$default$cl1            # L/min
  s <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = day, units = "mg bid",
                   change = "day", maintenance = 3 * day, target = band("auc24", 500, 400, 600),
                   reachBy = 3 * day, holdTo = 10 * day)
  maint <- s$rows$Dose[nrow(s$rows)]               # mg per q12h dose
  independent <- 2 * maint / (cl * 60)             # mg*h/L
  expect_true(independent >= 400 && independent <= 600)
  expect_equal(s$metric$Value[nrow(s$metric)], independent, tolerance = 0.01)
  expect_gt(s$inBand, 0.99)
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

test_that("the time between levels is a log-scale slider, and the dose changes only at a level", {
  # Steven L. Shafer, 2026-12-13: "a slider could represent time to next
  # assay, with a log scale from 1 day to 360 days"; "Build the
  # time-to-next-level slider".  From 4 hours, for drugs measured daily or
  # more often, to 360 days, each neighbor 1.25 to 2 times the one before
  times <- TDM_SCHEDULE_LEVEL_TIMES
  expect_equal(range(times), c(4 * hour, 360 * day))
  ratio <- times[-1] / times[-length(times)]
  expect_true(all(ratio >= 1.25 - 1e-9 & ratio <= 2 + 1e-9))
  expect_equal(tdmScheduleLevelLabel(times[c(1, 4, 5, 6, 10, 11, 12, 16, 17, 21)]),
               c("4 hours", "12 hours", "1 day", "2 days", "1 week", "10 days", "2 weeks",
                 "8 weeks", "90 days", "360 days"))
  # Every scheduled unit's dosing interval is a time the slider offers, so
  # its slider can start there
  intervals <- unique(vapply(scheduledUnits, scheduleInterval, numeric(1)))
  expect_true(all(vapply(intervals, function(i) any(abs(times - i) < 1e-6), logical(1))))
  expect_equal(tdmScheduleLevelsFirst("mg/hr"), 0L)
  expect_equal(times[tdmScheduleLevelsFirst("mg PO bid") + 1], 12 * hour)
  expect_equal(times[tdmScheduleLevelsFirst("mg SC qwk") + 1], 7 * day)
  # The slider holds a position, read back as its time; the browser's value
  # is untrusted, so anything else is no time at all
  expect_equal(tdmScheduleLevelMinutes(tdmScheduleLevelIndex(MINS_PER_WEEK)), MINS_PER_WEEK)
  expect_equal(times[tdmScheduleLevelIndex(9 * day) + 1], 10 * day)
  for (bad in list(NULL, NA, -1, 1.5, length(times), "a", c(1, 2), list(1)))
    expect_true(is.na(tdmScheduleLevelMinutes(bad)))

  # A rate's dose changes at any time; a scheduled unit's only at a dose,
  # so its time between levels is the nearest whole number of doses
  expect_equal(tdmScheduleChangeMinutes(6 * hour, "mg/hr"), 6 * hour)
  expect_equal(tdmScheduleChangeMinutes(12 * hour, "mg PO tid"), 16 * hour)
  expect_equal(tdmScheduleChangeMinutes(4 * hour, "mg PO qd"), day)
  expect_equal(tdmScheduleChangeMinutes(90 * day, "mg SC qwk"), 91 * day)
  expect_true(is.na(tdmScheduleChangeMinutes(NA_real_, "mg/hr")))
  expect_true(is.na(tdmScheduleChangeMinutes(0, "mg/hr")))
  # The names an R caller may still use
  expect_equal(tdmScheduleChangeMinutes("dose", "mg PO bid"), 12 * hour)
  expect_equal(tdmScheduleChangeMinutes("twoWeeks", "mg/day PO"), 14 * day)

  # A level less than half the time between levels before the maintenance
  # changes nothing: levels every 90 days from day 28 and a maintenance at
  # day 119 gave a dose for one day from day 118
  expect_equal(tdmScheduleSegments(28 * day, 90 * day, 119 * day) / day, c(28, 119))
  expect_equal(tdmScheduleSegments(28 * day, 7 * day, 119 * day) / day, seq(28, 119, 7))
  expect_equal(tdmScheduleSegments(28 * day, 14 * day, 119 * day) / day,
               c(seq(28, 112, 14), 119))
  # the start is always a segment's
  expect_equal(tdmScheduleSegments(0, day, 8 * hour), c(0, 8 * hour))

  # A time between levels that is not a whole number of doses is said
  given <- rows("lamotrigine", 0, 100, "mg PO bid")
  s <- tdmSchedule("lamotrigine", scheduleDrugs(given), given, noEvents, start = 7 * day,
                   units = "mg PO qd", change = 10 * day + 6 * hour, maintenance = 28 * day,
                   target = band("after", 8, 3, 15, after = 12 * hour), reachBy = 14 * day,
                   holdTo = 35 * day, step = 25)
  expect_equal(s$every, 10 * day)
  expect_equal(s$segments$Time / day, c(7, 17, 28))
  expect_true(any(grepl("A level every 10 days, the nearest whole number of mg PO qd doses",
                        s$notes, fixed = TRUE)))
  # and too many levels before the maintenance are refused, in those words
  expect_error(tdmSchedule("lamotrigine", scheduleDrugs(given), given, noEvents, start = 7 * day,
                           units = "mg PO qd", change = day, maintenance = 28 * day,
                           target = band("after", 8, 3, 15, after = 12 * hour),
                           reachBy = 14 * day, holdTo = 35 * day, step = 25),
               "draw levels less often", class = "tdmScheduleRefused")
  expect_error(tdmSchedule("lamotrigine", scheduleDrugs(given), given, noEvents, start = 7 * day,
                           units = "mg PO qd", change = NA_real_, maintenance = 21 * day,
                           target = band("after", 8, 3, 15, after = 12 * hour),
                           reachBy = 14 * day, holdTo = 28 * day, step = 25),
               "Choose the time between levels", class = "tdmScheduleRefused")
})

test_that("the dialog's defaults follow the drug, its levels and its range", {
  given <- rows("tacrolimus", 0, 3, "mg PO bid")
  drugs <- scheduleDrugs(given)
  d <- tdmScheduleDefaults("tacrolimus", drugs$tacrolimus, given, levels = 80 * hour,
                           drugDefaults = getDrugDefaultsGlobal(), plotMaximum = 7 * day)
  # From the next dose after the last level, in the drug's own unit, a level
  # a week (an oral unit, whatever the half-life: tacrolimus's is short)
  expect_equal(d$start, 84 * hour)
  expect_equal(d$units, "mg PO bid")
  expect_equal(d$levels, MINS_PER_WEEK)
  expect_equal(d$target[c("metric", "value", "lower", "upper")],
               list(metric = "trough", value = 7.5, lower = 4, upper = 11))
  expect_equal(d$step, 0.25)

  given <- rows("amiodarone", 0, 400, "mg/day PO")
  drugs <- scheduleDrugs(given)
  d <- tdmScheduleDefaults("amiodarone", drugs$amiodarone, given, levels = numeric(0),
                           drugDefaults = getDrugDefaultsGlobal(), plotMaximum = 112 * day)
  expect_equal(d$levels, MINS_PER_WEEK)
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

  # A drug with no therapeutic range drawn and no target recorded has no
  # default target
  given <- rows("posaconazole", 0, 300, "mg qd")
  d <- tdmScheduleDefaults("posaconazole", scheduleDrugs(given)$posaconazole, given, 600,
                           getDrugDefaultsGlobal(), 4 * day)
  expect_true(is.na(d$target$value))
  expect_null(d$target$source)
  # One with a target recorded in a range's place opens with it (vancomycin's
  # area under the curve over 24 hours, inst/extdata/tdmTargets.csv)
  given <- rows("vancomycin", 0, 1000, "mg bid")
  d <- tdmScheduleDefaults("vancomycin", scheduleDrugs(given)$vancomycin, given, 600,
                           getDrugDefaultsGlobal(), 4 * day)
  expect_identical(d$target$metric, "auc24")
  expect_equal(c(d$target$value, d$target$lower, d$target$upper), c(500, 400, 600))
  expect_equal(d$start, 720)
  # An intravenous unit has a level every 12 hours (a day before 2026-12-14)
  expect_equal(d$levels, 12 * hour)
  expect_equal(d$reachBy, d$start + 36 * hour)
})

test_that("the default time between levels follows the dose unit's route", {
  # Steven L. Shafer, 2026-12-14: "Use 12 hours as the default time between
  # levels for intravenous drugs, and 1 week as the default time between
  # levels for oral drugs".  The half-life (short, then 5 days) no longer
  # moves an intravenous or oral unit
  short <- 2 * hour
  long <- 5 * day
  for (halfLife in c(short, long)) {
    expect_equal(tdmScheduleLevelsDefault("mg/hr", halfLife), 12 * hour)
    expect_equal(tdmScheduleLevelsDefault("mcg/kg/min", halfLife), 12 * hour)
    expect_equal(tdmScheduleLevelsDefault("mg tid", halfLife), 12 * hour)
    expect_equal(tdmScheduleLevelsDefault("mg/day PO", halfLife), MINS_PER_WEEK)
    expect_equal(tdmScheduleLevelsDefault("mg PO bid", halfLife), MINS_PER_WEEK)
    expect_equal(tdmScheduleLevelsDefault("mg SL", halfLife), MINS_PER_WEEK)
  }
  # Never less than a repeated unit's dosing interval
  expect_equal(tdmScheduleLevelsDefault("mg qd", short), day)
  # The routes the rule does not name keep the half-life's: a day, or a week
  expect_equal(tdmScheduleLevelsDefault("IU SC bid", short), day)
  expect_equal(tdmScheduleLevelsDefault("IU SC bid", long), MINS_PER_WEEK)
  expect_equal(tdmScheduleLevelsDefault("mg/day TD", short), day)
  # A unit that cannot be read is not taken as intravenous
  expect_equal(tdmScheduleLevelsDefault(NA_character_, short), day)
  expect_equal(tdmScheduleLevelsDefault(NULL, long), MINS_PER_WEEK)
  # Each default is a time the slider offers
  expect_true(all(c(TDM_SCHEDULE_LEVELS_INTRAVENOUS, TDM_SCHEDULE_LEVELS_ORAL) %in%
                    TDM_SCHEDULE_LEVEL_TIMES))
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

  # Amiodarone's schedule from the start (700 for six weeks, then 400) with
  # a level a week: a target read at any time, so exactly a day before the
  # first level, on day 7, where the dose can next change, the engine's
  # curve there.  Until the time between levels was a slider (Steven L.
  # Shafer, 2026-12-13) it was a day before the first change the schedule
  # made, day 41, past the five levels the clinician chose
  DT <- rows("amiodarone", 0, 0, "mg/day PO")
  amiodarone <- function(change)
    tdmSchedule("amiodarone", scheduleDrugs(DT), DT, noEvents, start = 0, units = "mg/day PO",
                change = change, maintenance = 8 * 7 * day, target = band("curve", 1.5, 1, 2.5),
                reachBy = 21 * day, holdTo = 112 * day, step = 100, maxDose = 1600)
  s <- amiodarone("week")
  n <- tdmScheduleNextLevel(s, "mg/day PO", 0, "curve", day)
  expect_equal(n[c("time", "rule", "change", "dose")],
               list(time = 6 * day, rule = "beforeChange", change = 7 * day, dose = 700))
  expect_equal(n$value, approx(s$curve$Time, s$curve$Concentration, 6 * day, ties = "ordered")$y)
  # A level every four weeks: the dose can change only at days 28 and 56,
  # and does at both (800, 500, then 400; the help page quotes it), and the
  # next level is a day before day 28.  A level every year, past the
  # hold-to time: a day before the maintenance, the one change left
  monthly <- amiodarone(28 * day)
  expect_equal(monthly$rows$Dose, c(800, 500, 400))
  expect_equal(monthly$rows$Time / day, c(0, 28, 56))
  expect_equal(tdmScheduleNextLevel(monthly, "mg/day PO", 0, "curve", day)$time, 27 * day)
  expect_equal(tdmScheduleNextLevel(amiodarone(360 * day), "mg/day PO", 0, "curve", day)$time,
               55 * day)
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
  expect_match(text, "before the dose can next change, at 24")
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
    form <- as.character(output$tdmScheduleForm$html)
    expect_match(form, "model&#39;s typical patient|model's typical patient")
    # The time between levels, a slider whose positions the page shows as
    # the words written beside it, starting at bid's own interval
    expect_match(form, 'id="tdmScheduleLevels"', fixed = TRUE)
    expect_match(form, "data-level-labels=\"[&quot;4 hours&quot;,", fixed = TRUE)
    expect_match(form, sprintf('data-min="%d"', tdmScheduleLevelsFirst("mg bid")), fixed = TRUE)
    session$setInputs(tdmScheduleStart = "0.5", tdmScheduleUnits = "mg bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "1",
                      tdmScheduleMetric = "trough", tdmScheduleAfter = "",
                      tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "1.5", tdmScheduleHoldTo = "4",
                      tdmScheduleStep = "250", tdmScheduleMax = "")
    # A slider position the page does not have suggests nothing
    session$setInputs(tdmScheduleLevels = 99)
    session$setInputs(tdmScheduleSuggest = 1)
    expect_null(output$tdmScheduleResult)
    session$setInputs(tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY))
    # The slider between fewer changes and closer to the target, at the
    # default, its misses shown as written beside it; a position it does not
    # have suggests nothing
    expect_match(form, 'id="tdmScheduleChangeMiss"', fixed = TRUE)
    expect_match(form, "data-level-labels=\"[&quot;20%&quot;,", fixed = TRUE)
    expect_match(form, sprintf('data-from="%d"', tdmScheduleMissIndex(TDM_SCHEDULE_CHANGE_COST)),
                 fixed = TRUE)
    session$setInputs(tdmScheduleChangeMiss = 99)
    session$setInputs(tdmScheduleSuggest = 1)
    expect_null(output$tdmScheduleResult)
    session$setInputs(tdmScheduleChangeMiss = tdmScheduleMissIndex(TDM_SCHEDULE_CHANGE_COST))
    # Nothing the dialog's form holds travels in a link: what it writes
    # travels in the dose table
    ids <- unique(sub('^id="', "", sub('"$', "", regmatches(
      form, gregexpr('id="tdmSchedule[A-Za-z]+"', form))[[1]])))
    expect_true(length(ids) > 10)
    expect_equal(setdiff(ids, bookmarksToExclude), character(0))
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
