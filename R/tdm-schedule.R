# -----------------------------------------------------------------------------
# Suggest a schedule: a dose schedule from the Bayesian update
# -----------------------------------------------------------------------------
# Drafted by Claude Code, 2026-12-11, at the request of Steven L. Shafer ("Start
# phase 1 of the dose schedule tool"), from the design he asked for the same
# day, docs/tdm-dose-schedule.md, which says why Suggest Dosing (R/suggest.R)
# cannot serve drug monitoring and what is left for later phases.  Tests
# tests/testthat/test-tdm-schedule.R.
#
# The patient is the one the measured levels found: the drug list as the
# Bayesian update left it (the individual where levels were entered, the
# model's drug for the patient's covariates where none were), with the
# clinical events in force, at normal physiology.  The physiology sliders do
# not reach it (Steven L. Shafer, 2026-12-15, "Schedule ignores sliders"):
# the levels already reflect the patient's physiology, every function of it
# ("That applies to all functions, not just renal clearance"), so a slider
# would count it twice.  The app passes it as scheduleDrugs() in app_server().  The doses
# already given are kept.  From a start time at or after the drug's last
# level, the schedule is a series of SEGMENTS, each one row of the dose table
# in one unit, its dose running until the next segment's row: a rate unit
# ("mg/day PO") sets the rate, a scheduled unit ("mg PO bid") repeats until
# replaced (R/scheduled.R).  The last segment is the MAINTENANCE, which runs on
# past the horizon, as a prescription would.  A segment's dose may be 0, a hold.
# A COURSE (a 24-hour infusion of high-dose methotrexate) instead ends at the
# hold-to time: the drug is stopped there, and its last segment is judged
# within the course, with no steady state (built 2026-12-12 for the
# methotrexate teaching scenario Steven L. Shafer asked for that day).
#
# The target is read from the drug's plotted concentration as a METRIC (the
# concentration across the window, the trough before each dose, the
# concentration a stated time after each dose, or the average over each
# dosing interval), each a weighted sum of the concentration at a set of
# times.  Every one is linear in the concentration.
#
# The method (the design's "One framework"): least squares on the segments'
# doses, by bayesianSearch(), the Bayesian update's own bounded Gauss-Newton.
# The residuals, each relative to the target:
#   - from the reach-by time to the hold-to time, the metric against the
#     target, averaged over the window;
#   - before the reach-by time, only a metric above the target (loading is
#     not to overshoot: [decision 5]);
#   - anywhere, a stiff penalty on a metric above the band's top, and from
#     the reach-by time one as stiff below its bottom (overdose and underdose
#     equally bad: Steven L. Shafer, 2026-12-12);
#   - the maintenance at its steady state, TDM_SCHEDULE_STEADY_HALF_LIVES
#     terminal half-lives after it starts, against the target;
#   - a small penalty on the size of each change between neighboring
#     segments, which only smooths the unrounded doses.
# For a drug linear in its dose the concentration is the history plus a sum
# of segment responses, C = h + sum d_k u_k, each u_k simulated once with
# every segment's row present (so that every dose time is on the engine's
# time line), which is K + 1 simulations; every evaluation after that is a
# matrix product.  Phase 1 is for linear drugs only: a drug with saturable
# elimination, an INR or ACT, or a bioavailability that depends on the dose
# is refused before anything is simulated, and the rounded schedule is
# simulated once more and compared with the sum of its segments, so that a
# drug the engine runs nonlinearly here (carbamazepine inducing its own
# clearance with the antiseizure interactions on) is refused rather than
# given a wrong schedule.  Phase 3 continues the search for those.
#
# The doses are then rounded to a step: the rounded schedule closest to the
# target by the same measure, with each change of dose charged a fixed cost
# in place of the squared one (tdmScheduleRoundClosest(); [decision 4], Steven
# L. Shafer, 2026-12-13: "Use a fixed cost per change in the rounding search.
# Fewer changes would be the goal, because future dose changes require more
# drug assays, which are expensive").
# -----------------------------------------------------------------------------

# Why phase 1 cannot schedule a drug, or NULL: what makes its concentration
# depend on its dose other than in proportion.
tdmScheduleNonlinear <- function(drug, entry, concentrationUnits = NULL)
{
  if (is.null(entry)) return(paste0(drug, " has no model to schedule."))
  units <- if (is.null(concentrationUnits)) entry$Concentration.Units else concentrationUnits
  if (isTRUE(units %in% c("INR", "ACT")))
    return(paste0("A schedule for ", drug, "'s ", units,
                  " is not yet offered: the ", units, " is not in proportion to the dose."))
  # An osmotic agent's plot is the serum osmolality, most of which is not the
  # drug: asked to hold mannitol's band, phase 1 wrote a continuous 29 g/hr,
  # about 700 g a day (2026-12-25), several times the doses of the published
  # cases of mannitol-induced renal failure.  Its monitored quantity is its
  # osmolar gap (R/osmolarGap.R), which has no validated target.  (Until
  # 2026-12-27 the message also said that its units could not write separate
  # doses; they can since 2026-12-26, and the refusal does not rest on that.)
  if (isTRUE(units %in% "mOsm") || isOsmolarGapDrug(entry))
    return(paste0("A schedule for ", drug, " is not yet offered: its plot is the serum ",
                  "osmolality, most of which is not ", drug, ", and its measured level, ",
                  "the osmolar gap, has no validated target."))
  if (drugOnSaturableEngine(drug) || !is.null(entry$michaelisMenten))
    return(paste0("A schedule for ", drug, " is not yet offered: its elimination saturates, ",
                  "so its concentration is not in proportion to its dose."))
  dependent <- !is.null(entry$oralSaturation) || !is.null(entry$sublingualSaturation) ||
    isTRUE(entry$doseDependent) || !is.null(entry$scDoseBioavailability) ||
    !is.null(entry$oralZeroOrder$relativeF)
  if (dependent)
    return(paste0("A schedule for ", drug, " is not yet offered: its absorption or ",
                  "disposition depends on the size of each dose."))
  NULL
}

# The units a drug's schedule can be written in: its rate units and its
# scheduled units, not a target-controlled infusion.  `units` is the drug's
# Units as the session's Drug Library holds them (a list column of vectors)
# or as typed ("mg,mg/hr,mg bid,...").
tdmScheduleUnits <- function(units)
{
  all <- unlist(units, use.names = FALSE)
  if (length(all) == 0) return(character(0))
  all <- trimws(unlist(strsplit(as.character(all[!is.na(all)]), ",", fixed = TRUE)))
  unique(all[nzchar(all) & (isRateUnit(all) | isScheduledUnit(all)) & !isTciUnit(all)])
}

# A drug's units, from its entry: the Drug Library row it was built with
tdmScheduleEntryUnits <- function(entry)
{
  units <- entry$drugDefaults$Units
  if (length(unlist(units)) == 0) units <- entry$Units
  tdmScheduleUnits(units)
}

# The terminal half-life of a drug's plotted concentration, minutes, from the
# slowest exponent of its PK sets, or NA
tdmScheduleHalfLife <- function(entry)
{
  sets <- entry$PK
  if (is.null(sets)) return(NA_real_)
  if (!is.null(sets$k10)) sets <- list(sets)
  rates <- unlist(lapply(sets, function(set) {
    if (!is.list(set)) return(NULL)
    unlist(set[intersect(c("lambda_1", "lambda_2", "lambda_3"), names(set))])
  }))
  rates <- suppressWarnings(as.numeric(rates))
  rates <- rates[is.finite(rates) & rates > 0]
  if (length(rates) == 0) return(NA_real_)
  log(2) / min(rates)
}

# How long after one dose of a scheduled unit the plotted concentration
# peaks, minutes, within the dose's interval: 0 for a bolus, whose peak is
# the dose itself; a time on the engine's own time line, which is dense
# after a dose.  The patient is the drug's entry (the update's individual),
# and the dose is given alone, so the time is the drug's, not the regimen's,
# which at a steady state peaks a little sooner.  0 when it cannot be found.
tdmSchedulePeakDelay <- function(drug, units, entries, ET, interval)
{
  dose <- data.frame(Drug = drug, Time = 0, Dose = 1, Units = scheduleBaseUnit(units),
                     stringsAsFactors = FALSE)
  noEvents <- if (is.data.frame(ET)) ET[0, , drop = FALSE] else ET
  wide <- tryCatch(processdoseTable(dose, noEvents, entries, interval, FALSE)[[drug]]$wide,
                   error = function(e) NULL)
  if (is.null(wide) || nrow(wide) == 0) return(0)
  inside <- is.finite(wide$Plasma) & wide$Time >= 0 & wide$Time < interval
  if (!any(inside)) return(0)
  wide$Time[inside][which.max(wide$Plasma[inside])]
}

# The time between levels, minutes: the dose changes only where a level is
# drawn (Steven L. Shafer, 2026-12-13, "a slider could represent time to
# next assay"; "Build the time-to-next-level slider").  A number of minutes,
# the dialog's slider, which for a scheduled unit is taken to the nearest
# whole number of its doses, at least one (a level every 12 hours of a
# drug given once a day is a level a day); or, for an R caller, one of
# TDM_SCHEDULE_CHANGES' names, the control the slider replaced: "dose" is
# the unit's own interval
tdmScheduleChangeMinutes <- function(change, units)
{
  if (is.numeric(change)) {
    if (length(change) != 1 || !is.finite(change) || change <= 0) return(NA_real_)
    if (isTRUE(isScheduledUnit(units))) {
      interval <- scheduleInterval(units)
      return(interval * max(1, round(change / interval)))
    }
    return(change)
  }
  if (identical(change, "dose")) {
    if (isScheduledUnit(units)) return(scheduleInterval(units))
    return(NA_real_)
  }
  minutes <- TDM_SCHEDULE_CHANGE_MINUTES[change]
  if (is.na(minutes)) NA_real_ else unname(minutes)
}

# A time between levels in words: "4 hours", "1 day", "10 days", "2 weeks"
# (whole weeks to 8), "90 days"
tdmScheduleLevelLabel <- function(minutes)
{
  vapply(minutes, function(m) {
    count <- function(n, one) paste(trimws(formatC(n, format = "fg", digits = 6)),
                                    if (n == 1) one else paste0(one, "s"))
    if (!is.finite(m)) return("")
    if (m < MINS_PER_DAY - 1e-6) return(count(m / MINS_PER_HOUR, "hour"))
    days <- m / MINS_PER_DAY
    if (abs(days / 7 - round(days / 7)) < 1e-9 && days <= 56) return(count(days / 7, "week"))
    count(days, "day")
  }, character(1))
}

# The slider's position (0 for its first time) nearest a time between
# levels on its log scale, and the time at a position (NA for one the
# slider does not have: the browser's value is untrusted)
tdmScheduleLevelIndex <- function(minutes)
{
  if (length(minutes) != 1 || !is.finite(minutes) || minutes <= 0) return(0L)
  which.min(abs(log(TDM_SCHEDULE_LEVEL_TIMES) - log(minutes))) - 1L
}
tdmScheduleLevelMinutes <- function(index)
{
  index <- asScalarNumeric(index)
  if (length(index) != 1 || !is.finite(index) || index != round(index) || index < 0 ||
      index >= length(TDM_SCHEDULE_LEVEL_TIMES)) return(NA_real_)
  TDM_SCHEDULE_LEVEL_TIMES[index + 1]
}

# The slider between fewer changes and closer to the target: a position (0
# for fewer changes) holds one of TDM_SCHEDULE_CHANGE_MISSES, the steady miss
# whose cost a change must outweigh.  The position nearest a cost per
# change, the cost at a position (NA for one the slider does not have: the
# browser's value is untrusted), and a miss in words ("5%").
tdmScheduleMissIndex <- function(cost)
{
  if (length(cost) != 1 || !is.finite(cost) || cost < 0) cost <- TDM_SCHEDULE_CHANGE_COST
  which.min(abs(TDM_SCHEDULE_CHANGE_MISSES - sqrt(cost))) - 1L
}
tdmScheduleMissCost <- function(index)
{
  index <- asScalarNumeric(index)
  if (length(index) != 1 || !is.finite(index) || index != round(index) || index < 0 ||
      index >= length(TDM_SCHEDULE_CHANGE_MISSES)) return(NA_real_)
  TDM_SCHEDULE_CHANGE_MISSES[index + 1]^2
}
tdmScheduleMissLabel <- function(miss)
{
  paste0(trimws(formatC(100 * miss, format = "fg", digits = 6)), "%")
}

# The segments' start times, minutes: a level every `every` from the start
# until the maintenance, then the maintenance.  A level less than half the
# time between levels before the maintenance changes nothing: the segment
# before it runs on to the maintenance, which a time between levels chosen
# after the maintenance was typed would otherwise leave a day long (levels
# every 90 days from day 28, the maintenance at day 119: a dose for one day
# from day 118).
tdmScheduleSegments <- function(start, every, maintenance)
{
  if (maintenance <= start) return(start)
  n <- ceiling((maintenance - start) / every - 1e-9)
  times <- start + every * (seq_len(n) - 1)
  keep <- times < maintenance - 1e-6 &
    (seq_along(times) == 1 | maintenance - times >= every / 2 - 1e-6)
  c(times[keep], maintenance)
}

# The metric a therapeutic range's sampling time describes ("12 h after a
# dose", "24-hour trough", "average concentration at steady state"), as
# list(metric, after) with `after` in minutes
tdmScheduleMetricFromSampling <- function(sampling)
{
  s <- tolower(if (is.null(sampling) || is.na(sampling)) "" else as.character(sampling))
  if (grepl("average", s)) return(list(metric = "average", after = NA_real_))
  if (grepl("trough|just before the next dose", s)) return(list(metric = "trough", after = NA_real_))
  hours <- regmatches(s, regexpr("[0-9.]+ ?h(ours?)? after", s))
  if (length(hours) == 1) {
    value <- suppressWarnings(as.numeric(sub(" ?h.*$", "", hours)))
    if (is.finite(value) && value > 0)
      return(list(metric = "after", after = value * MINS_PER_HOUR))
  }
  list(metric = "curve", after = NA_real_)
}

# The times a metric reads the concentration at, and the weights that make
# each metric value from them.
#
# metric: one of TDM_SCHEDULE_METRICS; after, minutes, for "after"
# doses: the schedule's dose times (a scheduled unit), or NULL for a rate
#   unit, for which every metric is the concentration itself
# from, to: the metric values' range of times (the first a schedule can move)
# curve: for the concentration, the times it is read at
# Returns list(when, i, time, w): metric value i is sum(w * C(time)) over its
# rows; `when` is the time each metric value stands for.
tdmScheduleMetricRows <- function(metric, after, doses, from, to, curve = NULL)
{
  # AUC24 at steady state is 24 h times the average concentration over a
  # dosing interval: the "average" rows with every weight scaled by the hours
  # in a day, so the metric value is an area in the plot's units times hours
  # (vancomycin's AUC24/MIC target, Rybak 2020).  A maintenance regimen, not a
  # course -- the course's cumulative area is the separate "auc" metric.
  scale <- 1
  if (identical(metric, "auc24")) { scale <- HOURS_PER_DAY; metric <- "average" }
  core <- function() {
    empty <- list(when = numeric(0), i = integer(0), time = numeric(0), w = numeric(0))
    if (to <= from) return(empty)
    pointwise <- function(times) {
      times <- sort(unique(times[times > from & times <= to]))
      list(when = times, i = seq_along(times), time = times, w = rep(1, length(times)))
    }
    if (is.null(doses) || metric == "curve") {
      if (is.null(curve)) {
        step <- (to - from) / TDM_SCHEDULE_CURVE_POINTS
        curve <- from + step * seq_len(TDM_SCHEDULE_CURVE_POINTS)
      }
      return(pointwise(curve))
    }
    doses <- sort(unique(doses))
    if (metric == "trough")
      return(pointwise(doses[doses > from] - TDM_SCHEDULE_TROUGH_OFFSET))
    nextDose <- c(doses[-1], Inf)
    if (metric == "after") {
      times <- pmin(doses + after, nextDose - TDM_SCHEDULE_TROUGH_OFFSET)
      return(pointwise(times[doses >= from]))
    }
    # The average over each whole dosing interval in the range, by the
    # midpoint rule
    use <- which(doses >= from & nextDose <= to + 1e-6)
    if (length(use) == 0) return(empty)
    n <- TDM_SCHEDULE_AVERAGE_POINTS
    out <- empty
    for (k in seq_along(use)) {
      a <- doses[use[k]]
      b <- nextDose[use[k]]
      out$when <- c(out$when, (a + b) / 2)
      out$i <- c(out$i, rep(k, n))
      out$time <- c(out$time, a + (b - a) * (seq_len(n) - 0.5) / n)
      out$w <- c(out$w, rep(1 / n, n))
    }
    out
  }
  rows <- core()
  rows$w <- rows$w * scale
  rows
}

# The rows of a course's area under the curve, one metric value read at the
# course's end `to`: the trapezoidal rule from `from` to `end`, on a uniform
# grid with every time the curve may bend at (`kinks`: the doses and the
# course's stop) added, and past `end` the terminal phase's area, C(end) times
# the terminal half-life over log 2.  Concentrations in the plot's units and
# time in minutes give an area in the plot's units times hours.
tdmScheduleAucRows <- function(from, to, end, kinks, halfLife)
{
  grid <- sort(unique(c(seq(from, end, length.out = TDM_SCHEDULE_AUC_POINTS),
                        kinks[is.finite(kinks) & kinks > from & kinks < end])))
  dt <- diff(grid) / MINS_PER_HOUR
  w <- c(dt, 0) / 2 + c(0, dt) / 2
  if (is.finite(halfLife) && halfLife > 0)
    w[length(w)] <- w[length(w)] + halfLife / log(2) / MINS_PER_HOUR
  list(when = to, i = rep(1L, length(grid)), time = grid, w = w)
}

# A metric's values from the concentration at `times` (a vector, or a matrix
# with a column per segment)
tdmScheduleApply <- function(rows, times, C)
{
  C <- as.matrix(C)
  if (length(rows$when) == 0) return(matrix(0, 0, ncol(C)))
  j <- match(rows$time, times)
  out <- rowsum(rows$w * C[j, , drop = FALSE], rows$i, reorder = TRUE)
  dimnames(out) <- NULL
  out
}

# The changes of dose between neighboring segments of each schedule (one per
# column of D), whatever their size: a change is a dose that differs from the
# one before it by more than rounding (doses rounded to one step are equal
# exactly; the tolerance is for doses computed another way)
tdmScheduleChanges <- function(D)
{
  D <- as.matrix(D)
  if (nrow(D) < 2) return(rep(0, ncol(D)))
  size <- pmax(abs(D[-1, , drop = FALSE]), abs(D[-nrow(D), , drop = FALSE]))
  colSums(abs(diff(D)) > 1e-9 * size)
}

# Doses rounded to `step`: the rounded schedule closest to the target, by
# the same measure the fit minimizes, `objective(D)`, which takes a matrix of
# schedules (one per column) and returns each one's value.  Steven L. Shafer,
# 2026-12-12: "Round to be as close to the target as possible. Assume that
# overdose and underdose are equally bad."  Held within 0 and the largest
# dose's step.  No step (NA or 0): the doses as they are.
#
# First a good rounding: every combination of the step below and the step
# above each fitted dose (while there are at most TDM_SCHEDULE_ROUND_BOX of
# them), improved by one step up or down at one segment, or up at one and
# down at another, until no such move is closer.  That is not always the
# closest (it missed 2 of 300 random problems built to be hard, by up to
# 6.6%), so then, given `quadratic`, list(M, y) with ||M d - y||^2 never more
# than objective(d) (the objective's squares, without its one-sided terms),
# a sphere search (Schnorr and Euchner's enumeration on M's QR) visits every
# rounded schedule that could be closer than the best so far and measures it,
# which proves the result the closest.  The search stops after
# TDM_SCHEDULE_ROUND_NODES nodes, keeping the best it found; attr(, "proven")
# says whether it finished, and attr(, "nodes") how many it visited.
#
# `changeCost` is what `objective` charges for each change of dose between
# neighboring segments, whatever its size (TDM_SCHEDULE_CHANGE_COST; Steven
# L. Shafer, 2026-12-13: "Use a fixed cost per change in the rounding search.
# Fewer changes would be the goal, because future dose changes require more
# drug assays, which are expensive").  `quadratic` then leaves it out, being
# no quadratic, and the search adds it as it goes: the changes between the
# segments it has placed are a cost no schedule completed from them can
# avoid, which keeps the bound, and with it the proof.  The first pass also
# tries joining each run of equal doses to the run before or after it, and
# `seeds`, rounded schedules in doses (one per column; the schedules found
# at larger costs), so that the search starts from the closest of them.
tdmScheduleRoundClosest <- function(doses, step, maxDose, objective, quadratic = NULL,
                                    changeCost = 0, seeds = NULL)
{
  if (!is.finite(step) || step <= 0) return(doses)
  top <- if (is.finite(maxDose)) floor(maxDose / step + 1e-9) else Inf
  K <- length(doses)
  changeCost <- if (is.finite(changeCost) && changeCost > 0) changeCost else 0
  x <- doses / step
  low <- pmin(pmax(floor(x + 1e-9), 0), top)
  high <- pmin(pmax(ceiling(x - 1e-9), 0), top)
  best <- pmin(pmax(round(x), 0), top)
  bestValue <- objective(matrix(best * step, ncol = 1))
  better <- function(candidates) {
    values <- objective(candidates * step)
    i <- which.min(values)
    if (length(i) && values[i] < bestValue) {
      best <<- candidates[, i]
      bestValue <<- values[i]
      TRUE
    } else FALSE
  }
  if (!is.null(seeds)) {
    seeds <- as.matrix(seeds)
    if (nrow(seeds) == K && ncol(seeds) > 0)
      better(pmin(pmax(round(seeds / step), 0), top))
  }
  vary <- which(high > low)
  if (length(vary) && 2^length(vary) <= TDM_SCHEDULE_ROUND_BOX) {
    n <- 2^length(vary)
    for (first in seq(0, n - 1, by = TDM_SCHEDULE_ROUND_CHUNK)) {
      index <- first:min(n - 1, first + TDM_SCHEDULE_ROUND_CHUNK - 1)
      bits <- vapply(seq_along(vary) - 1, function(b) (index %/% 2^b) %% 2, numeric(length(index)))
      candidates <- matrix(low, K, length(index))
      candidates[vary, ] <- low[vary] + t(matrix(bits, ncol = length(vary)))
      better(candidates)
    }
  }
  moves <- cbind(diag(K), -diag(K))
  if (K > 1) {
    pairs <- which(upper.tri(diag(K)) | lower.tri(diag(K)), arr.ind = TRUE)
    moves <- cbind(moves, vapply(seq_len(nrow(pairs)), function(p) {
      m <- numeric(K); m[pairs[p, 1]] <- 1; m[pairs[p, 2]] <- -1; m
    }, numeric(K)))
  }
  # Each run of equal doses set to the dose of the run before it, or after it:
  # one change fewer, which a step at a time may not reach when each step
  # alone is worse
  joins <- function(b) {
    if (K < 2 || changeCost == 0) return(NULL)
    first <- c(1L, which(diff(b) != 0) + 1L)
    last <- c(first[-1] - 1L, K)
    out <- NULL
    for (r in seq_along(first)) {
      run <- first[r]:last[r]
      if (r > 1) { z <- b; z[run] <- b[first[r] - 1L]; out <- cbind(out, z) }
      if (r < length(first)) { z <- b; z[run] <- b[last[r] + 1L]; out <- cbind(out, z) }
    }
    out
  }
  for (move in seq_len(TDM_SCHEDULE_ROUND_MOVES)) {
    candidates <- best + moves
    candidates <- cbind(candidates[, colSums(candidates < 0 | candidates > top) == 0, drop = FALSE],
                        joins(best))
    if (ncol(candidates) == 0 || !better(candidates)) break
  }

  proven <- FALSE
  searched <- 0
  if (!is.null(quadratic)) {
    # The QR without pivoting, so that the segments are placed from the last
    # to the first, each beside a neighbor already placed, which the changes'
    # cost prunes; a segment the bound hardly sees (one long before the
    # window, whose effect there is the slow exponential alone, as its
    # neighbors' is) is held by its cap instead
    # The bound has a row for each reading, and there may be fewer readings
    # than segments: a trough, or an interval's area, is read once for each
    # dose, and with a level drawn at every dose there is a segment for each
    # too.  Its triangle then had no row for the last segments, and the
    # search stopped on R's own "missing value where TRUE/FALSE needed"
    # (vancomycin given twice a day to an area over 24 hours, with the
    # dialog's own defaults: five readings, six segments; found 2026-12-27
    # while the HTTP endpoint was built, R/api-engines.R).  Rows of zeros add
    # nothing to the squares and give every segment a row; a segment the
    # readings do not see is then held by its cap, as one whose column is
    # proportional to a neighbor's already was.
    boundM <- quadratic$M * step
    boundY <- quadratic$y
    if (nrow(boundM) < K) {
      boundY <- c(boundY, numeric(K - nrow(boundM)))
      boundM <- rbind(boundM, matrix(0, K - nrow(boundM), K))
    }
    decomposition <- qr(boundM, tol = 0)
    R <- qr.R(decomposition)
    order <- decomposition$pivot
    yHat <- qr.qty(decomposition, boundY)[seq_len(K)]
    floorValue <- max(sum(boundY^2) - sum(yHat^2), 0)
    # `cap`, the most each segment's dose can be in a schedule closer than the
    # best so far, in steps: the largest dose, and `quadratic$limit(bestValue)`
    # where given (in doses), which holds for every schedule closer than that
    cap <- rep(top, K)
    if (is.function(quadratic$limit)) {
      limit <- suppressWarnings(as.numeric(quadratic$limit(bestValue)))
      if (length(limit) == K)
        cap <- pmin(cap, ifelse(is.na(limit), Inf, pmax(floor(limit / step + 1e-9), 0)))
    }
    flat <- 1e-12 * max(abs(diag(R)), .Machine$double.xmin)
    w <- numeric(K)
    # the same schedule in the segments' own order, NA where not yet placed,
    # for the changes between neighbors
    placed <- rep(NA_real_, K)
    nodes <- 0
    stopped <- FALSE
    # w is the schedule in the pivoted order, filled from the last place;
    # `changes` counts those between the segments placed so far
    visit <- function(k, partial, changes) {
      if (stopped) return(invisible())
      j <- order[k]
      beside <- if (changeCost > 0) placed[c(j - 1L, j + 1L)[c(j > 1, j < K)]] else numeric(0)
      beside <- beside[!is.na(beside)]
      aim <- yHat[k] - if (k < K) sum(R[k, (k + 1):K] * w[(k + 1):K]) else 0
      room <- bestValue - floorValue - partial - changeCost * changes
      if (room <= 0) return(invisible())
      if (abs(R[k, k]) > flat) {
        centre <- aim / R[k, k]
        reach <- sqrt(room) / abs(R[k, k])
        lo <- max(0, ceiling(centre - reach))
        hi <- min(cap[j], floor(centre + reach))
      } else {
        # A segment the bound does not see: any dose up to its cap, or, with
        # none, no proof
        if (aim^2 >= room) return(invisible())
        if (!is.finite(cap[j])) { stopped <<- TRUE; return(invisible()) }
        centre <- if (length(beside)) beside[1] else 0
        lo <- 0
        hi <- cap[j]
      }
      if (!(hi >= lo)) return(invisible())
      # Never more values than the nodes left to visit: a step tiny against
      # the doses (or no largest dose) makes the range far longer than any
      # search could visit, and building it whole held the worker (Devin's
      # review of PR 1267).  The values nearest the centre come first, so
      # those are the ones kept.
      left <- TDM_SCHEDULE_ROUND_NODES - nodes + 1
      if (hi - lo + 1 > left) {
        middle <- min(max(round(centre), lo), hi)
        lo <- max(lo, middle - left)
        hi <- min(hi, middle + left)
      }
      values <- seq(lo, hi)
      # A neighbor's dose first, which adds no change: schedules with few
      # changes are found early, and then prune the rest
      values <- values[order(!(values %in% beside), abs(values - centre))]
      if (length(values) > left) values <- values[seq_len(left)]
      here <- partial + (R[k, k] * values - aim)^2
      now <- changes +
        if (length(beside)) rowSums(outer(values, beside, "!=")) else numeric(length(values))
      for (i in seq_along(values)) {
        nodes <<- nodes + 1
        if (nodes > TDM_SCHEDULE_ROUND_NODES) { stopped <<- TRUE; return(invisible()) }
        if (floorValue + here[i] + changeCost * now[i] >= bestValue) next
        w[k] <<- values[i]
        placed[j] <<- values[i]
        if (k > 1) visit(k - 1, here[i], now[i]) else {
          z <- numeric(K); z[order] <- w
          value <- objective(matrix(z * step, ncol = 1))
          if (value < bestValue) { best <<- z; bestValue <<- value }
        }
        placed[j] <<- NA_real_
      }
    }
    visit(K, 0, 0)
    proven <- !stopped
    searched <- nodes
  }
  structure(best * step, proven = proven, nodes = searched)
}

# Suggest a dose schedule for a drug from a start time on
#
# The schedule for the patient the plot draws (see the header of
# R/tdm-schedule.R and docs/tdm-dose-schedule.md).  Phase 1: drugs linear in
# their dose, concentration targets, rate and scheduled units.
#
# @param drug the drug
# @param drugs the drug list as the Bayesian update left it (bayesUpdate()'s
#   `drugs`: the PK, no simulation)
# @param DT the dose table, times in minutes (doseTableIV())
# @param ET the event table
# @param start the time the schedule starts, minutes: the drug's rows at or
#   after it are the plan it replaces, and those before it are kept
# @param units the unit the schedule is written in, one of the drug's rate or
#   scheduled units
# @param change the time between levels, where the dose may change: minutes
#   (the dialog's slider; a scheduled unit takes the nearest whole number of
#   its doses), or one of TDM_SCHEDULE_CHANGES, the control it replaced
# @param maintenance the time the maintenance starts, minutes
# @param target list(metric, value, lower, upper, after, from): the metric
#   (one of TDM_SCHEDULE_METRICS), its target value and band in the drug's
#   plotted units (lower and upper may be NA; for "auc" the plotted units
#   times hours), for "after" the time after each dose, minutes, and for
#   "auc" the time the course's area starts, minutes
# @param reachBy the time the target should be reached, minutes
# @param holdTo the time it should be held to, minutes
# @param step the dose step the schedule is rounded to (NA: none)
# @param maxDose the largest dose (NA: none)
# @param notBefore the drug's last measured level, minutes (NA: none), before
#   which the schedule may not start, nor at which change a dose
# @param antiseizureInteractions are the antiseizure interactions on?
# @param timeLimit seconds; no simulation is started after it
# @param stopTime the time the app stops simulating, for unsustainable
#   hypoxia (hypoxiaStop() in R/app_server.R), minutes, or NA: nothing past
#   it is simulated, so the target cannot be held past it
# @param course does the schedule end at the hold-to time, as a course of
#   chemotherapy does?  Then the drug is stopped there, the last segment is
#   not a maintenance that runs on, and nothing is judged at a steady state
# @param changeCost what the rounding charges for each change of dose
#   between neighboring segments, whatever its size, in the objective's
#   units (the square of a steady miss, a fraction of the target): the
#   dialog's slider between fewer changes and closer to the target, 0 for
#   the closest schedule whatever its changes.  It acts on the rounding
#   alone, so with no dose step it does nothing
# @param longest the latest time the target may be held to, and the latest
#   the maintenance's steady state is read at, minutes: the longest plot the
#   app offers (BAYES_MAX_TIME, a year) unless the caller names its own
#   (bayesianLongest(), R/bayesian.R: AmiodaroneR's, for a drug taken for
#   years).  Appended; a constant of the caller's code, never a number a user
#   typed
# @returns a list: `segments` (Time, Dose, Continuous), `rows` (the dose
#   table rows to write, Drug, Time in minutes, Dose, Units: the stops of
#   what runs at the start, then the schedule, equal neighbors joined, and
#   for a course its stop at the hold-to time),
#   `metric` (Time and Value of the target metric, simulated), `curve` (Time
#   and Concentration, simulated), `steady` (the maintenance's metric at
#   `steadyTime`, or NA), `inBand`, `highest`, `notes`, `halfLife`, `course`
#   (the time the course ends, or NA)
tdmSchedule <- function(drug, drugs, DT, ET, start, units, change, maintenance,
                        target, reachBy, holdTo, step = NA_real_, maxDose = NA_real_,
                        notBefore = NA_real_, antiseizureInteractions = FALSE,
                        timeLimit = TDM_SCHEDULE_MAX_SECONDS, stopTime = NA_real_,
                        course = FALSE, changeCost = TDM_SCHEDULE_CHANGE_COST,
                        longest = BAYES_MAX_TIME)
{
  course <- isTRUE(course)
  longest <- bayesianLongest(longest)
  refuse <- function(...) stop(structure(class = c("tdmScheduleRefused", "error", "condition"),
                                         list(message = paste0(...), call = NULL)))
  deadline <- proc.time()[["elapsed"]] + timeLimit
  entries <- drugs[vapply(drugs, function(e) is.null(e$companionOf), logical(1))]
  entry <- entries[[drug]]
  if (is.null(entry)) refuse(drug, " is not in the dose table.")
  why <- tdmScheduleNonlinear(drug, entry)
  if (!is.null(why)) refuse(why)
  offered <- tdmScheduleEntryUnits(entry)
  if (!isTRUE(units %in% offered))
    refuse("Choose a unit ", drug, " is given in: ", paste(offered, collapse = ", "), ".")

  number <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    if (length(x) != 1) NA_real_ else x
  }
  start <- number(start); maintenance <- number(maintenance)
  reachBy <- number(reachBy); holdTo <- number(holdTo)
  # A course's area is one number, read at the course's end: it has no time
  # to be reached by
  if (identical(as.character(target$metric), "auc") && is.finite(start)) reachBy <- start
  step <- number(step); maxDose <- number(maxDose); notBefore <- number(notBefore)
  if (!is.finite(start) || start < 0) refuse("The start time could not be read.")
  if (is.finite(notBefore) && start < notBefore - 1e-6)
    refuse("The schedule must start at or after ", drug, "'s last measured level, ",
           "so that the doses the update fitted are kept.")
  if (!is.finite(maintenance) || maintenance < start)
    refuse("The maintenance must start at or after the schedule's start.")
  if (!is.finite(reachBy) || reachBy < start)
    refuse("The target must be reached at or after the schedule's start.")
  if (!is.finite(holdTo) || holdTo <= reachBy)
    refuse("The target must be held to a time after it is reached.")
  if (maintenance > holdTo)
    refuse("The maintenance must start by the time the target is held to.")
  # A course stops at the hold-to time, so its last segment must start before
  if (course && maintenance > holdTo - 1e-6)
    refuse("The course ends at the hold-to time: its last dose change must come before it.")
  if (holdTo > longest)
    refuse("The target can be held to ", formatMinutes(longest), " at most.")
  # Nothing is simulated past unsustainable hypoxia, the plot included, so
  # the schedule is not judged past it either (Devin's review of PR 1267)
  stopTime <- number(stopTime)
  if (is.finite(stopTime) && holdTo > stopTime)
    refuse("The simulation stops for unsustainable hypoxia at ", formatMinutes(stopTime),
           ": the target can be held only to that time.")
  if (is.finite(step) && step < 0) refuse("The dose step must be 0 or more.")
  if (!is.numeric(changeCost) || length(changeCost) != 1 || !is.finite(changeCost) ||
      changeCost < 0)
    refuse("Choose between fewer changes and closer to the target.")
  if (is.finite(maxDose) && maxDose <= 0) refuse("The largest dose must be above 0.")

  metric <- as.character(target$metric)
  if (length(metric) != 1 || !metric %in% TDM_SCHEDULE_METRICS)
    refuse("Choose what the target is read as.")
  value <- number(target$value)
  lower <- number(target$lower)
  upper <- number(target$upper)
  after <- number(target$after)
  if (!is.finite(value) || value <= 0) refuse("Enter a target above 0.")
  if (is.finite(upper) && upper < value) refuse("The band's top must be at or above the target.")
  if (is.finite(lower) && lower > value) refuse("The band's bottom must be at or below the target.")
  # The area under the curve of a course (Evans 1998's systemic exposure to
  # high-dose methotrexate): from the course's start, which may be before the
  # schedule's (the doses given so far count), to well after its end
  aucFrom <- number(target$from)
  if (metric == "auc") {
    if (!course)
      refuse("An area under the curve is read over a course: tick A course, so that the ",
             "drug stops at the hold-to time.")
    if (!is.finite(aucFrom) || aucFrom < 0)
      refuse("Enter the time the course's area under the curve starts.")
    if (aucFrom > start + 1e-6)
      refuse("The area under the curve must start at or before the schedule's start.")
  }
  if (metric == "after" && !(is.finite(after) && after > 0))
    refuse("Enter the time after each dose the target is read at.")

  every <- tdmScheduleChangeMinutes(change, units)
  if (!is.finite(every) || every <= 0)
    refuse(if (is.numeric(change)) "Choose the time between levels."
           else "Choose how often the dose may change (every dose needs a scheduled unit).")
  scheduled <- isScheduledUnit(units)
  interval <- if (scheduled) scheduleInterval(units) else NA_real_
  onGrid <- function(x) abs(x / interval - round(x / interval)) < 1e-6
  if (scheduled && !onGrid(every))
    refuse("With ", units, " the dose can change only at a dose: choose changes ",
           "at a multiple of its interval.")
  if (scheduled && !onGrid(maintenance - start))
    refuse("With ", units, " the maintenance must start at a dose, a whole number of ",
           "intervals after the schedule's start.")
  # A level read after each dose is read before the next: past the interval
  # it would be another dose's (the reading is held to a minute before the
  # next dose, which for a delay of one interval is the trough; Devin's
  # review of PR 1267)
  if (metric == "after" && scheduled && after > interval + 1e-6)
    refuse("The target is read ", formatMinutes(after), " after each dose, longer than ",
           units, "'s interval of ", formatMinutes(interval), ": read it within the ",
           "interval, or choose a unit given less often.")
  # Counted before they are built: the times are a vector of the count's
  # length, and the count is the caller's to set (a level every millionth of
  # a day to a maintenance 200 days on is 288 million, which took 16 s and
  # 8.9 GB here before the refusal below was reached; Devin's review of
  # PR 1469, the HTTP endpoint having put these entries in a request).  The
  # segments are that many or one fewer (tdmScheduleSegments()), so past the
  # limit by more than one is past it whichever.
  most <- (maintenance - start) / every
  if (!is.finite(most) || most > TDM_SCHEDULE_MAX_SEGMENTS + 1)
    refuse("The schedule would have ",
           if (is.finite(most)) paste(format(ceiling(most), big.mark = ",", scientific = FALSE),
                                      "segments or more")
           else "more segments than can be counted",
           ", more than the ", TDM_SCHEDULE_MAX_SEGMENTS,
           " it can fit: draw levels less often, or start the maintenance sooner.")
  segments <- tdmScheduleSegments(start, every, maintenance)
  K <- length(segments)
  if (K > TDM_SCHEDULE_MAX_SEGMENTS)
    refuse("The schedule would have ", K, " segments, more than the ", TDM_SCHEDULE_MAX_SEGMENTS,
           " it can fit: draw levels less often, or start the maintenance sooner.")

  notes <- character(0)
  # A scheduled unit's doses are where its dose can change, so a time
  # between levels that is not a whole number of them is taken to the
  # nearest that is, and said
  if (is.numeric(change) && abs(every - change) > 1e-6)
    notes <- c(notes, paste0("A level every ", tdmScheduleLevelLabel(every), ", the nearest ",
                             "whole number of ", units, " doses to the ",
                             tdmScheduleLevelLabel(change), " chosen."))
  dosed <- intersect(unique(c(as.character(DT$Drug), drug)), names(entries))
  relevant <- bayesianRelevantDrugs(drug, entries, dosed, antiseizureInteractions)
  base <- if (is.null(DT)) NULL else DT[DT$Drug %in% relevant, , drop = FALSE]
  time <- if (is.null(base)) numeric(0) else suppressWarnings(as.numeric(base$Time))
  mine <- !is.null(base) & as.character(base$Drug) == drug
  # The drug's plan from the start on is replaced; its history is kept
  history <- if (is.null(base)) NULL else base[mine & !is.na(time) & time < start, , drop = FALSE]

  # A schedule that starts at the last level may change a rate there, which
  # leaves the level as it was, but not a dose given then: the update read
  # the level after it (a bolus at the level's time is in the level), so a
  # changed dose would change the fit the schedule was computed for (Devin's
  # review of PR 1267).  A dose then is the schedule's own first one, a dose
  # row of the drug at the start (which the schedule replaces), or a repeat
  # of a schedule running then (which the schedule's stop or its first row
  # replaces).  A repeat a little before the start is also replaced, within
  # SCHEDULE_TIME_TOLERANCE (sequenceRepeats()), so a start that close after
  # the level must not take a repeat at or before it (CodeRabbit on PR 1267).
  atLevel <- is.finite(notBefore) && abs(start - notBefore) <= 1e-6
  nearLevel <- is.finite(notBefore) && start < notBefore + SCHEDULE_TIME_TOLERANCE
  if (nearLevel) {
    atStart <- function(t) is.finite(t) & abs(t - start) <= 1e-6
    doseThen <- atLevel && scheduled
    if (!doseThen && atLevel && any(mine)) {
      given <- suppressWarnings(as.numeric(base$Dose[mine]))
      doseThen <- any(atStart(time[mine]) & is.finite(given) & given > 0 &
                        !isRateUnit(base$Units[mine]))
    }
    if (!doseThen && !is.null(history) && nrow(history)) {
      running <- scheduledSequences(data.frame(
        Drug = as.character(history$Drug), Time = suppressWarnings(as.numeric(history$Time)),
        Dose = suppressWarnings(as.numeric(history$Dose)), Units = as.character(history$Units),
        stringsAsFactors = FALSE))$sequences
      # each running schedule's last repeat at or before the start
      last <- running$start + running$interval *
        floor((start - running$start) / running$interval + 1e-9)
      doseThen <- any(running$stop > last + 1e-6 & last >= start - SCHEDULE_TIME_TOLERANCE &
                        last <= notBefore + 1e-6)
    }
    if (doseThen)
      refuse("The schedule starts at ", drug, "'s last measured level and would change ",
             "the dose given then, which the update fitted: start it after the level.")
  }
  base <- if (is.null(base)) NULL else base[!mine | is.na(time) | time < start, , drop = FALSE]

  # The steady state of the maintenance, read this many half-lives after it
  # starts, within the longest plot and the plot's other limits
  halfLife <- tdmScheduleHalfLife(entry)
  steadyTime <- NA_real_
  # A course has no maintenance to run on, so no steady state
  if (is.finite(halfLife) && !course) {
    wanted <- maintenance + TDM_SCHEDULE_STEADY_HALF_LIVES * halfLife
    if (wanted > holdTo) {
      steadyTime <- min(wanted, longest, if (is.finite(stopTime)) stopTime)
      if (steadyTime <= holdTo + 1e-6) steadyTime <- NA_real_
      else if (steadyTime < wanted)
        notes <- c(notes, paste0("The maintenance is judged at ", formatMinutes(steadyTime),
                                 ", still short of its steady state."))
    }
  }

  # What runs at the start, stopped there, so that the history ends where
  # the schedule begins (stopAdministration()'s 0 rows): one in the
  # schedule's own unit is ended by the schedule's first row
  stopsFor <- function(end) {
    if (is.null(history) || nrow(history) == 0) return(character(0))
    text <- data.frame(Drug = as.character(history$Drug),
                       Time = minutesToDisplayTime(history$Time, "minutes"),
                       Dose = as.character(history$Dose), Units = as.character(history$Units),
                       stringsAsFactors = FALSE)
    running <- ongoingAdministration(text, drug, start, end, timeFormat("minutes", "relative"))
    if (any(running$kind == "tci"))
      refuse("A target-controlled infusion of ", drug, " is running at the start: ",
             "stop it before the schedule starts.")
    stopped <- setdiff(unique(running$units), units)
    # A schedule in the schedule's own lane (another frequency on the same
    # route, or any whole-day oral schedule) is replaced by its first row
    if (scheduled && length(stopped))
      stopped <- stopped[!(isScheduledUnit(stopped) & scheduleLane(stopped) == scheduleLane(units))]
    stopped
  }

  # Rows of the drug in the dose table's columns
  template <- if (!is.null(DT)) DT[0, , drop = FALSE] else
    data.frame(Drug = character(0), Time = numeric(0), Dose = numeric(0), Units = character(0))
  newRows <- function(times, doseValues, unitsOf) {
    n <- length(times)
    out <- data.frame(Drug = rep(drug, n), Time = as.numeric(times),
                      Dose = as.numeric(doseValues), Units = rep(unitsOf, length.out = n),
                      stringsAsFactors = FALSE)
    for (col in setdiff(names(template), names(out))) out[[col]] <- rep(template[[col]][NA_integer_], n)
    out[, names(template), drop = FALSE]
  }

  # The end simulated: the steady state, unless its tail would break the
  # plot's limits, when the maintenance is judged at the hold-to time alone
  end <- if (is.finite(steadyTime)) steadyTime else holdTo
  # An area is integrated TDM_SCHEDULE_AUC_TAIL_COURSES course lengths past
  # the end (99.7% of a 24-hour methotrexate course's area by 72 hours past
  # it), then the terminal phase's tail is added
  if (metric == "auc") {
    end <- min(holdTo + TDM_SCHEDULE_AUC_TAIL_COURSES * (holdTo - aucFrom), longest)
    if (is.finite(stopTime) && end > stopTime) {
      end <- stopTime
      notes <- c(notes, paste0("The area under the curve is taken to ", formatMinutes(stopTime),
                               ", where the simulation stops for unsustainable hypoxia."))
    }
  }
  stops <- stopsFor(end)
  stopRows <- newRows(rep(start, length(stops)), rep(0, length(stops)), stops)
  # A course's own stop at the hold-to time: a 0 rate, or a scheduled 0, which
  # ends its sequence (R/scheduled.R)
  if (course) stopRows <- rbind(stopRows, newRows(holdTo, 0, units))
  probe <- function() rbind(base, stopRows, newRows(segments, rep(1, K), units))
  problem <- bayesianHorizonProblem(drug, probe(), end + 1)
  if (!is.null(problem) && is.finite(steadyTime)) {
    notes <- c(notes, paste("The maintenance is judged at the hold-to time alone:",
                            "its steady state is past the plot's limits."))
    steadyTime <- NA_real_
    end <- holdTo
    problem <- bayesianHorizonProblem(drug, probe(), end + 1)
  }
  if (!is.null(problem)) refuse(sub("could not be updated", "cannot be scheduled", problem))

  # The metric's values from the start to the end, each read where it
  # stands: before the reach-by time (one-sided), in the window, and the
  # last at or before the steady state
  doses <- if (scheduled) start + interval * seq(0, floor((end - start) / interval + 1e-9)) else NULL
  # A course gives no dose at or after its end
  if (course && scheduled) doses <- doses[doses < holdTo - 1e-6]
  curveStep <- (holdTo - start) / TDM_SCHEDULE_CURVE_POINTS
  curve <- c(start + curveStep * seq_len(TDM_SCHEDULE_CURVE_POINTS),
             if (is.finite(steadyTime)) steadyTime)
  # With one dose past the end, which the schedule gives but nothing here
  # simulates: the trough before it, and the last dose's reading after it,
  # can fall before the end (a trough a minute before a dose just past the
  # hold-to time was never read; CodeRabbit on PR 1267)
  # A course gives no dose past its end: its last interval is read only where
  # the course ends at the dose it leaves out
  ahead <- if (scheduled) doses[length(doses)] + interval
  if (course && length(ahead) && ahead > holdTo + 1e-6) ahead <- NULL
  rowsAll <- if (metric == "auc") {
    kinks <- c(segments, holdTo, suppressWarnings(as.numeric(history$Time)))
    tdmScheduleAucRows(aucFrom, holdTo, end, kinks,
                       if (is.finite(stopTime) && end >= stopTime) NA_real_ else halfLife)
  } else tdmScheduleMetricRows(metric, after, c(doses, ahead), start, end, curve = curve)
  # The concentration of a repeated dose peaks after each dose, between the
  # curve's readings (a bolus's at the dose itself), so the curve is also
  # read at each dose's peak, which the band's top and the highest take and
  # the fit to the target does not (Devin's review of PR 1267: a 28-day
  # curve read every 168 minutes passed between every daily bolus)
  peaks <- integer(0)
  if (metric == "curve" && scheduled) {
    rise <- tdmSchedulePeakDelay(drug, units, entries, ET, interval)
    peakTimes <- doses + rise
    peakTimes <- peakTimes[peakTimes >= start - 1e-9 & peakTimes <= holdTo + 1e-9]
    if (length(peakTimes)) {
      n0 <- length(rowsAll$when)
      peaks <- n0 + seq_along(peakTimes)
      rowsAll$when <- c(rowsAll$when, peakTimes)
      rowsAll$i <- c(rowsAll$i, peaks)
      rowsAll$time <- c(rowsAll$time, peakTimes)
      rowsAll$w <- c(rowsAll$w, rep(1, length(peakTimes)))
    }
  }
  when <- rowsAll$when
  pre <- setdiff(which(when < reachBy - 1e-9), peaks)
  win <- setdiff(which(when >= reachBy - 1e-9 & when <= holdTo + 1e-9), peaks)
  if (length(win) == 0)
    refuse("No ", tolower(names(TDM_SCHEDULE_METRICS)[TDM_SCHEDULE_METRICS == metric]),
           " falls between the reach-by and hold-to times.")
  steadyAt <- if (is.finite(steadyTime))
    setdiff(which(when > holdTo + 1e-9 & when <= steadyTime + 1e-9), peaks)
  steadyAt <- if (length(steadyAt)) max(steadyAt) else integer(0)
  times <- sort(unique(rowsAll$time))
  maximum <- end + 1

  simulate <- function(doseValues) {
    if (proc.time()[["elapsed"]] > deadline)
      stop(structure(class = c("tdmScheduleTimeLimit", "error", "condition"),
                     list(message = "time limit", call = NULL)))
    run <- rbind(base, stopRows, newRows(segments, doseValues, units))
    out <- withOutputTimes(times, processdoseTable(
      run, ET, entries, maximum, FALSE, antiseizureInteractions = antiseizureInteractions))
    wide <- out[[drug]]$wide
    if (is.null(wide) || nrow(wide) == 0) return(list(values = rep(0, length(times)), wide = NULL))
    at <- match(times, wide$Time)
    values <- wide$Plasma[at]
    if (anyNA(at)) values[is.na(at)] <- stats::approx(wide$Time, wide$Plasma, times[is.na(at)],
                                                      rule = 2)$y
    list(values = values, wide = wide)
  }

  # The basis: the history alone, and each segment at a reference dose
  reference <- if (is.null(history)) numeric(0) else
    suppressWarnings(as.numeric(history$Dose[as.character(history$Units) == units]))
  reference <- reference[is.finite(reference) & reference > 0]
  reference <- if (length(reference)) max(reference) else if (is.finite(maxDose)) maxDose / 4 else 1
  basis <- tryCatch({
    h <- simulate(rep(0, K))$values
    A <- vapply(seq_len(K), function(k) {
      d <- rep(0, K); d[k] <- reference
      (simulate(d)$values - h) / reference
    }, numeric(length(times)))
    list(h = h, A = matrix(A, ncol = K))
  }, tdmScheduleTimeLimit = function(e) NULL)
  if (is.null(basis))
    refuse("The schedule could not be computed within ", timeLimit, " seconds: ",
           "draw levels less often, or hold the target for a shorter time.")
  h <- basis$h
  A <- basis$A

  # Each metric value is linear in the doses: m = mh + mA d
  mh <- drop(tdmScheduleApply(rowsAll, times, h))
  mA <- tdmScheduleApply(rowsAll, times, A)
  nWin <- length(win)
  nBand <- length(win) + length(pre)
  if (!any(abs(mA[c(win, steadyAt), ]) > 0))
    refuse("No segment of the schedule changes ", drug, "'s concentration between the ",
           "reach-by and hold-to times.")
  # The band's limits relative to the target.  Above the top is penalized
  # everywhere; below the bottom from the reach-by time on, the concentration
  # being expected to start below it while it climbs.
  top <- (upper - value) / value
  bottom <- (lower - value) / value
  residuals <- function(d) {
    m <- (mh + drop(mA %*% d) - value) / value
    r <- m[win] / sqrt(nWin)
    if (length(pre)) r <- c(r, pmax(m[pre], 0) / sqrt(nWin))
    if (is.finite(upper))
      r <- c(r, sqrt(TDM_SCHEDULE_BAND_WEIGHT / nBand) * pmax(m[c(pre, win, steadyAt, peaks)] - top, 0))
    if (is.finite(lower))
      r <- c(r, sqrt(TDM_SCHEDULE_BAND_WEIGHT / nBand) * pmax(bottom - m[c(win, steadyAt)], 0))
    if (length(steadyAt)) r <- c(r, sqrt(TDM_SCHEDULE_STEADY_WEIGHT) * m[steadyAt])
    if (K > 1) r <- c(r, sqrt(TDM_SCHEDULE_CHANGE_WEIGHT / K) * diff(d) / doseScale)
    r
  }
  # The measure the rounding compares, for many schedules at once (one per
  # column of D): sum(residuals(d)^2) with each change of dose charged
  # changeCost, whatever its size, in place of the fit's
  # squared change (Steven L. Shafer, 2026-12-13: "Use a fixed cost per change
  # in the rounding search. Fewer changes would be the goal, because future
  # dose changes require more drug assays, which are expensive")
  objectiveFor <- function(cost) function(D) {
    D <- as.matrix(D)
    m <- (mh + mA %*% D - value) / value
    v <- colSums(m[win, , drop = FALSE]^2) / nWin
    if (length(pre)) v <- v + colSums(pmax(m[pre, , drop = FALSE], 0)^2) / nWin
    if (is.finite(upper))
      v <- v + TDM_SCHEDULE_BAND_WEIGHT / nBand *
        colSums(pmax(m[c(pre, win, steadyAt, peaks), , drop = FALSE] - top, 0)^2)
    if (is.finite(lower))
      v <- v + TDM_SCHEDULE_BAND_WEIGHT / nBand *
        colSums(pmax(bottom - m[c(win, steadyAt), , drop = FALSE], 0)^2)
    if (length(steadyAt)) v <- v + TDM_SCHEDULE_STEADY_WEIGHT * m[steadyAt, ]^2
    if (K > 1 && cost > 0) v <- v + cost * tdmScheduleChanges(D)
    v
  }
  objective <- objectiveFor(changeCost)
  # The starting point: the doses that hold the target in the window and at
  # steady state, by linear least squares, within the bounds
  M <- mA[win, , drop = FALSE] / sqrt(nWin)
  y <- (value - mh[win]) / sqrt(nWin)
  if (length(steadyAt)) {
    M <- rbind(M, sqrt(TDM_SCHEDULE_STEADY_WEIGHT) * mA[steadyAt, , drop = FALSE])
    y <- c(y, sqrt(TDM_SCHEDULE_STEADY_WEIGHT) * (value - mh[steadyAt]))
  }
  G <- crossprod(M)
  first <- tryCatch(drop(solve(G + diag(max(diag(G)) * 1e-9, K), crossprod(M, y))),
                    error = function(e) rep(0, K))
  first[!is.finite(first)] <- 0
  upperBound <- if (is.finite(maxDose)) maxDose else Inf
  first <- pmin(pmax(first, 0), upperBound)
  # The doses' scale, for the fit's squared change: the largest dose allowed,
  # or failing that the largest of the starting doses.  It shapes only the
  # starting point the rounding searches from, which the rounding's own
  # measure, a fixed cost per change, then decides between (and, with no step
  # to round to, the schedule itself)
  doseScale <- if (is.finite(maxDose)) maxDose else max(first, reference)
  if (!is.finite(doseScale) || doseScale <= 0) doseScale <- 1
  search <- function(free, fixed) {
    resid <- function(x) { d <- fixed; d[free] <- x; residuals(d) }
    bayesianSearch(resid, fixed[free], rep(0, sum(free)), rep(upperBound, sum(free)),
                   delta = 1e-4)$par
  }
  continuous <- search(rep(TRUE, K), first)

  # The objective's squares, without its one-sided terms or the changes'
  # cost: never more than the objective, the bound the rounding's search
  # proves its result with (adding the changes' cost as it goes)
  quadratic <- local({
    M <- mA[win, , drop = FALSE] / (value * sqrt(nWin))
    y <- (value - mh[win]) / (value * sqrt(nWin))
    if (length(steadyAt)) {
      M <- rbind(M, sqrt(TDM_SCHEDULE_STEADY_WEIGHT) * mA[steadyAt, , drop = FALSE] / value)
      y <- c(y, sqrt(TDM_SCHEDULE_STEADY_WEIGHT) * (value - mh[steadyAt]) / value)
    }
    # The most each segment's dose can be in a schedule whose objective is
    # below B.  A dose adds to every reading after it and none takes away (a
    # concentration's response to a dose is never negative), so each reading
    # is at least what the history and that one dose give it, and each term
    # of the objective at least its value there: the terms that grow with
    # the concentration (the window's and the steady state's squares, the
    # one-sided term before the reach-by time, the band's top) summed as
    # functions of that one dose must stay below B.  It bounds the segments
    # the quadratic hardly sees, which the window reads only through the slow
    # exponential that their neighbors' doses share.
    terms <- list(
      list(rows = c(win, pre), weight = 1 / nWin, over = 0),
      list(rows = steadyAt, weight = TDM_SCHEDULE_STEADY_WEIGHT, over = 0),
      if (is.finite(upper))
        list(rows = c(pre, win, steadyAt, peaks), weight = TDM_SCHEDULE_BAND_WEIGHT / nBand,
             over = top))
    terms <- Filter(function(x) !is.null(x) && length(x$rows), terms)
    alpha <- unlist(lapply(terms, function(x) (mh[x$rows] - value) / value - x$over))
    weight <- unlist(lapply(terms, function(x) rep(x$weight, length(x$rows))))
    beta <- do.call(rbind, lapply(terms, function(x) mA[x$rows, , drop = FALSE] / value))
    floorOf <- function(b) sum(weight * pmax(alpha + b, 0)^2)
    limit <- function(B) vapply(seq_len(K), function(k) {
      slope <- pmax(beta[, k], 0)
      if (!any(slope > 0) || floorOf(slope * 0) >= B) return(if (any(slope > 0)) 0 else Inf)
      high <- 1
      while (floorOf(slope * high) < B) {
        high <- high * 2
        if (high > 1e300) return(Inf)
      }
      low <- 0
      for (i in 1:60) {
        middle <- (low + high) / 2
        if (floorOf(slope * middle) < B) low <- middle else high <- middle
      }
      high
    }, numeric(1))
    list(M = M, y = y, limit = limit)
  })
  rounded <- tdmScheduleRoundClosest(continuous, step, maxDose, objective, quadratic,
                                     changeCost = changeCost)
  # A search that stopped at its node limit unproven is run again, started
  # from the schedules found at each of the slider's larger costs, from the
  # fewest changes on, each of those searches started from the ones before
  # it: a small cost prunes little, and alone the search stopped with a
  # schedule that, by its own measure, the larger cost's beat (amiodarone on
  # a step of 50 mg/day at 3%: 0.00457 against 0.00352), so that moving the
  # slider toward the target gave fewer changes and a larger miss.  The
  # larger costs, pruning much, are quick.  A proven schedule is the closest
  # of all, which nothing started elsewhere can better, so it is kept.
  larger <- sort(TDM_SCHEDULE_CHANGE_MISSES^2, decreasing = TRUE)
  larger <- larger[larger > changeCost * (1 + 1e-9)]
  if (is.finite(step) && step > 0 && !isTRUE(attr(rounded, "proven")) && length(larger) &&
      proc.time()[["elapsed"]] < deadline) {
    seeds <- matrix(as.numeric(rounded), ncol = 1)
    for (cost in larger) {
      found <- tdmScheduleRoundClosest(continuous, step, maxDose, objectiveFor(cost), quadratic,
                                       changeCost = cost, seeds = seeds)
      seeds <- cbind(seeds, as.numeric(found))
    }
    rounded <- tdmScheduleRoundClosest(continuous, step, maxDose, objective, quadratic,
                                       changeCost = changeCost, seeds = seeds)
  }
  if (is.finite(step) && step > 0 && !isTRUE(attr(rounded, "proven")))
    notes <- c(notes, paste0("The rounding is the closest found in the time allowed, not shown ",
                             "to be the closest of all."))
  # The cost acts on the rounding alone: said where it was moved and does
  # nothing, so that it is not thought to have acted
  if (!(is.finite(step) && step > 0) && changeCost != TDM_SCHEDULE_CHANGE_COST)
    notes <- c(notes, paste0("The doses are not rounded, so the choice between fewer changes and ",
                             "closer to the target does nothing: give a dose step for it to act."))
  rounded <- as.numeric(rounded)

  # The rounded schedule as the engine simulates it, against the sum of its
  # segments: a drug the engine runs nonlinearly here is refused
  final <- tryCatch(simulate(rounded), tdmScheduleTimeLimit = function(e) NULL)
  if (is.null(final))
    refuse("The schedule could not be computed within ", timeLimit, " seconds.")
  predicted <- h + drop(A %*% rounded)
  # Against the target, or for an area (in other units) the largest
  # concentration
  gap <- max(abs(final$values - predicted)) /
    (if (metric == "auc") max(abs(predicted), .Machine$double.xmin) else value)
  if (!is.finite(gap) || gap > TDM_SCHEDULE_LINEAR_TOLERANCE)
    refuse("A schedule for ", drug, " is not yet offered here: its concentration is not in ",
           "proportion to its dose (with the antiseizure interactions on, a drug that ",
           "induces its own clearance).")

  # The metric as the engine simulates it, to the hold-to time, and at the
  # steady state
  simulated <- drop(tdmScheduleApply(rowsAll, times, final$values))
  shown <- setdiff(which(when <= holdTo + 1e-9), peaks)
  metricTable <- data.frame(Time = when[shown], Value = simulated[shown])
  within <- (if (is.finite(lower)) simulated >= lower * (1 - 1e-9) else TRUE) &
    (if (is.finite(upper)) simulated <= upper * (1 + 1e-9) else TRUE)
  within <- rep_len(within, length(simulated))

  # The rows: the stops, then the schedule with equal neighbors joined
  keep <- c(TRUE, diff(rounded) != 0)
  rows <- rbind(
    data.frame(Drug = rep(drug, length(stops)), Time = rep(start, length(stops)),
               Dose = rep(0, length(stops)), Units = stops, stringsAsFactors = FALSE),
    data.frame(Drug = drug, Time = segments[keep], Dose = rounded[keep], Units = units,
               stringsAsFactors = FALSE),
    if (course)
      data.frame(Drug = drug, Time = holdTo, Dose = 0, Units = units, stringsAsFactors = FALSE)
  )
  wide <- final$wide
  list(
    segments = data.frame(Time = segments, Dose = rounded, Continuous = continuous),
    rows = rows,
    removed = if (is.null(DT)) 0L else
      sum(as.character(DT$Drug) == drug & !is.na(suppressWarnings(as.numeric(DT$Time))) &
            suppressWarnings(as.numeric(DT$Time)) >= start),
    metric = metricTable,
    curve = if (is.null(wide)) data.frame(Time = numeric(0), Concentration = numeric(0)) else
      data.frame(Time = wide$Time, Concentration = wide$Plasma),
    steady = if (length(steadyAt)) simulated[steadyAt] else NA_real_,
    steadyTime = if (length(steadyAt)) when[steadyAt] else NA_real_,
    inBand = mean(within[win]),
    highest = max(simulated[c(win, pre, peaks)]),
    linearGap = gap,
    halfLife = halfLife,
    # the time between levels, minutes, after a scheduled unit's rounding
    every = every,
    course = if (course) holdTo else NA_real_,
    notes = notes,
    # the measure the fit and the rounding minimize, for any schedule (one per
    # column), and its value for this one
    objective = objective,
    value = objective(rounded),
    quadratic = quadratic
  )
}

# When to take the next level: a sample rule, offered when the clinician asks
# for it (Steven L. Shafer, 2026-12-12: "After deciding a dose, ask if the
# clinician wants a suggestion for when the next level should be taken.
# Often it isn't necessary. For example, many drugs are taken at trough
# levels, before the next pill", then "Yes, build a sample rule now").
# [decision 11] of the design, Claude's rule, not settled:
#   - at one of the target's own readings, so at the drug's sampling point (a
#     trough just before a dose; a stated time after one; the middle of a
#     dosing interval for an average; any time for a concentration);
#   - before the dose can next change, the first level of the time between
#     levels chosen (or the maintenance, if that is sooner): the last
#     reading at least a day (or half the time to it, if that is shorter)
#     before it, so that the level shows the dose given and comes back in
#     time to change it.  Until the slider (Steven L. Shafer, 2026-12-13:
#     "Build the time-to-next-level slider") it was before the first
#     change the schedule made, which skipped the levels the clinician had
#     chosen while the dose stayed the same;
#   - where the dose cannot change before the hold-to time: the first
#     reading by which the metric has gone 90% of the way from its first
#     reading to its steady state, or the last reading before the hold-to
#     time if it has not got there by then.
# A concentration target (metric "curve") is read on an even grid, not at a
# point of the dosing interval, so its time is exact instead: the lead
# before the change itself, or the reading's time rounded up to
# `unitMinutes` (the plot's unit) and held to the last reading; its value
# is the engine's curve there (result$curve).
# The readings are the engine's simulation of the rounded schedule
# (result$metric).  Returns list(time, value, rule, change, dose), the rule
# "beforeChange", "steady" or "holdTo" and the dose of the first segment, or
# NULL with no reading after the start.
tdmScheduleNextLevel <- function(result, units, start, metric = "trough", unitMinutes = NA_real_)
{
  # A course's area is not one level that a draw would read
  if (identical(metric, "auc")) return(NULL)
  readings <- result$metric[result$metric$Time > start + 1e-9, , drop = FALSE]
  if (nrow(readings) == 0) return(NULL)
  own <- result$rows[result$rows$Units == units, , drop = FALSE]
  dose <- if (nrow(own)) own$Dose[which.min(own$Time)] else NA_real_
  hasCurve <- !is.null(result$curve) && nrow(result$curve) > 1
  anyTime <- identical(metric, "curve") && hasCurve
  # The level a draw at the time would read: the curve there.  An average's
  # reading stands at the interval's middle but is the interval's mean, which
  # no draw reads (CodeRabbit on PR 1267); a trough's or a time after the
  # dose's is the concentration at its time already.
  fromCurve <- hasCurve && metric %in% c("curve", "average", "auc24")
  at <- function(time, rule, change = NA_real_) {
    value <- if (fromCurve) stats::approx(result$curve$Time, result$curve$Concentration, time,
                                          ties = "ordered")$y
             else readings$Value[match(time, readings$Time)]
    list(time = time, value = value, rule = rule, change = change, dose = dose)
  }
  last <- readings$Time[nrow(readings)]
  # Where the dose can next change: the first level, or the maintenance if
  # that is sooner, and for a course its stop (a result that carries no time
  # between levels: where its dose changes)
  every <- if (is.null(result$every)) NA_real_ else result$every
  chances <- if (is.finite(every)) c(start + every, result$segments$Time, own$Time[own$Dose == 0])
             else own$Time
  chances <- sort(chances[chances > start + 1e-9 & chances <= last + 1e-6])
  if (length(chances)) {
    change <- chances[1]
    lead <- min(MINS_PER_DAY, (change - start) / 2)
    if (anyTime) return(at(change - lead, "beforeChange", change))
    before <- which(readings$Time <= change - lead + 1e-6)
    if (length(before)) return(at(readings$Time[max(before)], "beforeChange", change))
  }
  rounded <- function(time) {
    if (!anyTime || !is.finite(unitMinutes) || unitMinutes <= 0) return(time)
    min(ceiling(time / unitMinutes - 1e-9) * unitMinutes, last)
  }
  steady <- result$steady
  if (is.finite(steady)) {
    first <- readings$Value[1]
    near <- which(abs(readings$Value - steady) <= 0.1 * abs(first - steady) + 1e-12 * abs(steady))
    if (length(near)) return(at(rounded(readings$Time[near[1]]), "steady"))
  }
  at(last, "holdTo")
}

# A dose step for doses of about `dose`: 2.5 in the place below its first
# digit (400 mg/day: 25; 3 mg: 0.25; 1000 mg: 250), or NA
tdmScheduleStep <- function(dose)
{
  dose <- suppressWarnings(as.numeric(dose))
  dose <- dose[is.finite(dose) & dose > 0]
  if (length(dose) == 0) return(NA_real_)
  2.5 * 10^(floor(log10(max(dose))) - 1)
}

# The target a drug opens Suggest a schedule with, in the session's units.
#
# Where its therapeutic range is drawn: the range's metric (from its sampling
# time) and the Drug Library's Typical, Lower and Upper.  Where it is not and
# a target is RECORDED for the drug (inst/extdata/tdmTargets.csv,
# R/tdmTargets.R: vancomycin's area under the curve over 24 hours, 2027-01-01,
# [decision 1] of the design taken for that drug): the recorded reading and
# numbers, converted from the units the table states them in to the units
# the session's Drug Library shows for the drug.  Otherwise no value (the
# clinician types it).
#
# `basis` says which, "range" or "recorded", for the sentence a dialog puts
# under the numbers (tdmScheduleTargetNote()); NULL with no value.
tdmScheduleTargetDefault <- function(drug, drugDefaults)
{
  none <- list(metric = "curve", after = NA_real_, value = NA_real_, lower = NA_real_,
               upper = NA_real_, source = NULL, basis = NULL)
  range <- therapeuticRange(drug)
  i <- match(drug, drugDefaults$Drug)
  if (is.na(i)) return(none)
  number <- function(x) suppressWarnings(as.numeric(x))
  if (!is.null(range) && identical(range$band_status, "drawn")) {
    metric <- tdmScheduleMetricFromSampling(range$sampling)
    return(c(metric, list(value = number(drugDefaults$Typical[i]), lower = number(drugDefaults$Lower[i]),
                          upper = number(drugDefaults$Upper[i]),
                          source = paste0(range$sampling, "; ", range$source), basis = "range")))
  }
  recorded <- tdmTarget(drug)
  if (is.null(recorded)) return(none)
  # The table's numbers are in the units it states, and the session may show
  # the drug in others (mcg/mL or ng/mL): an area scales as its concentration
  scale <- mcgPerMlScale(recorded$concentration_units) /
    mcgPerMlScale(drugDefaults$Concentration.Units[i])
  list(metric = recorded$metric,
       after = if (identical(recorded$metric, "after")) recorded$after_hours * MINS_PER_HOUR
               else NA_real_,
       value = recorded$value * scale, lower = recorded$lower * scale,
       upper = recorded$upper * scale,
       source = paste0(recorded$use, "; ", recorded$source), basis = "recorded")
}

# The sentence a schedule dialog puts under the target's numbers, saying
# where they came from, or NULL where the clinician types them.  One
# function for stanpumpR's dialog and TDMEngineR's, so that the two say the
# same of one drug.
tdmScheduleTargetNote <- function(target)
{
  if (is.null(target) || is.null(target$source)) return(NULL)
  if (identical(target$basis, "recorded"))
    return(paste0("A recorded target, not a therapeutic range: ", target$source, "."))
  paste0("From the therapeutic range: ", target$source, ".")
}

# ---- A target is a number and what it is read as, together ----------------
#
# A dialog opens with the drug's default target in its three fields (the
# target and its band) and with the reading those numbers are for.  The
# reading is a menu beside them, and the numbers are not the menu's to keep:
# 500 is vancomycin's area under the curve over 24 hours, in mcg/mL x h, and
# left in the fields with the reading changed to a trough it is a trough of
# 500 mcg/mL, for which the tool wrote 36,750 mg twice a day (Devin's review
# of PR 1510, 2027-01-02, reproduced in stanpumpR's dialog; the mirror,
# tacrolimus's trough of 7.5 ng/mL left as an area, was there before and is
# the case the schedule endpoint's rule was written for, PR 1469).  So:
#
#   - when the reading changes to another KIND of quantity
#     (tdmScheduleMetricKind()) the fields still holding the default's numbers
#     are emptied, and the sentence saying where the numbers came from is
#     hidden; changed back with nothing typed, they are put back
#     (tdmScheduleTargetOnMetric(), tdmScheduleKindCondition());
#   - Suggest refuses a default's number under a reading of another kind,
#     whatever the page did (tdmScheduleCarriedTarget()): the emptying is the
#     browser's, a round trip after the menu changed, and every value from a
#     browser is untrusted.
#
# Readings of one kind (a trough, an interval's average, the whole curve)
# share units, and a number moved between them is the user's to judge, as it
# was: the fields are left as they are.

# What kind of quantity a target read as `metric` is: a concentration (the
# curve, a trough, a time after each dose, an interval's average), a
# maintenance regimen's area over 24 hours, or a course's area
tdmScheduleMetricKind <- function(metric)
{
  metric <- if (is.character(metric) && length(metric) == 1 && !is.na(metric)) metric else ""
  if (metric %in% c("auc", "auc24")) metric else "concentration"
}

# A default target as a dialog shows it: its reading, and the three strings
# its fields open with ("" for none), named value, lower and upper
tdmScheduleShownTarget <- function(target)
{
  list(metric = target$metric,
       shown = c(value = tdmScheduleShown(target$value), lower = tdmScheduleShown(target$lower),
                 upper = tdmScheduleShown(target$upper)))
}

# The three fields as the browser sent them, each one string
tdmScheduleEnteredTarget <- function(entered)
{
  one <- function(x) if (is.null(x)) "" else trimws(asScalarString(x))
  entered <- as.list(entered)
  c(value = one(entered[[1]]), lower = one(entered[[2]]), upper = one(entered[[3]]))
}

# Do a field and a default hold the same number?  (A blank default is never
# carried: there was nothing to carry.)
tdmScheduleSameNumber <- function(entered, shown)
{
  a <- suppressWarnings(as.numeric(entered))
  b <- suppressWarnings(as.numeric(shown))
  nzchar(shown) & ((is.finite(a) & is.finite(b) & abs(a - b) <= 1e-9 * pmax(1, abs(b))) |
                     entered == shown)
}

# What the three fields should hold once the reading is `metric`: NULL to
# leave them, or the three strings to set.  `entered` is what they hold
# (value, lower, upper) and `default` the dialog's default
# (tdmScheduleShownTarget()).
tdmScheduleTargetOnMetric <- function(metric, entered, default)
{
  if (is.null(default) || !nzchar(default$shown[["value"]])) return(NULL)
  entered <- tdmScheduleEnteredTarget(entered)
  same <- identical(tdmScheduleMetricKind(metric), tdmScheduleMetricKind(default$metric))
  # the default's numbers under a reading of another kind: emptied
  if (!same && all(tdmScheduleSameNumber(entered, default$shown) | !nzchar(default$shown)) &&
      all(nzchar(entered) == nzchar(default$shown)))
    return(c(value = "", lower = "", upper = ""))
  # back to the default's kind with nothing typed: the default again
  if (same && !any(nzchar(entered))) return(default$shown)
  NULL
}

# The sentence that refuses a default's number under a reading of another
# kind, or NULL
tdmScheduleCarriedTarget <- function(metric, entered, default)
{
  if (is.null(default) || !nzchar(default$shown[["value"]])) return(NULL)
  if (identical(tdmScheduleMetricKind(metric), tdmScheduleMetricKind(default$metric))) return(NULL)
  entered <- tdmScheduleEnteredTarget(entered)
  if (!any(tdmScheduleSameNumber(entered, default$shown))) return(NULL)
  label <- function(m) {
    name <- names(TDM_SCHEDULE_METRICS)[match(m, TDM_SCHEDULE_METRICS)]
    if (is.na(name)) "another reading" else paste0(tolower(substr(name, 1, 1)), substring(name, 2))
  }
  paste0("The target and band shown are the ones the dialog opened with, for a target read as ",
         label(default$metric), ". Read as ", label(metric),
         " they are a different quantity: enter the target and band for that reading.")
}

# The JavaScript condition, for a conditionalPanel, that the reading chosen
# in the menu `inputId` is of the same kind as `metric`
tdmScheduleKindCondition <- function(inputId, metric)
{
  kind <- tdmScheduleMetricKind(metric)
  same <- unname(TDM_SCHEDULE_METRICS)[vapply(unname(TDM_SCHEDULE_METRICS), function(m)
    identical(tdmScheduleMetricKind(m), kind), logical(1))]
  paste0("[", paste0("'", same, "'", collapse = ","), "].indexOf(input.", inputId, ") >= 0")
}

# The default time between levels for a dose unit, minutes: 12 hours for an
# intravenous unit, a week for an oral or sublingual one (Steven L. Shafer,
# 2026-12-14), and for the other routes a week where the drug's terminal
# half-life (`halfLife`, minutes) is at least TDM_SCHEDULE_WEEKLY_HALF_LIFE,
# else a day.  Never less than a repeated unit's dosing interval, the
# soonest its dose can change.
tdmScheduleLevelsDefault <- function(units, halfLife)
{
  units <- asScalarString(units)
  route <- if (length(units) == 1 && !is.na(units) && nzchar(units)) doseRoute(units) else NA
  every <- if (identical(route, ROUTE_IV)) TDM_SCHEDULE_LEVELS_INTRAVENOUS
           else if (isTRUE(route %in% TDM_SCHEDULE_ORAL_ROUTES)) TDM_SCHEDULE_LEVELS_ORAL
           else if (isTRUE(is.finite(halfLife) && halfLife >= TDM_SCHEDULE_WEEKLY_HALF_LIFE))
             MINS_PER_WEEK
           else MINS_PER_DAY
  if (isTRUE(isScheduledUnit(units))) every <- max(every, scheduleInterval(units))
  every
}

# The schedule dialog's defaults for a drug
#
# @param drug the drug
# @param entry its entry in the drug list
# @param DT the dose table, minutes
# @param levels its measured levels' times, minutes
# @param drugDefaults the session's Drug Library
# @param plotMaximum the end of the plot, minutes
# @returns a list: start, units, levels (the time between levels),
#   maintenance, reachBy, holdTo (minutes or names), target
#   (tdmScheduleTargetDefault()), step, maxDose, lastLevel,
#   halfLife, course (does the drug's plan end in a stop?), aucFrom (where a
#   course's area under the curve starts, minutes)
# @param given what the caller has already chosen of `units`, `start` and
#   `levels` (the time between levels, minutes), each in place of its default,
#   so that the defaults that follow from it (the reach-by and hold-to times,
#   the maintenance, the dose step) follow from what was chosen.  The dialogs
#   give none: their user sees every entry and changes it there.  The HTTP
#   API gives what its request names (apiTdmSchedule(), R/api-engines.R),
#   whose caller sees no form.  A unit given is kept where the drug's plan is
#   a course that ends in another unit: the stop row says that the course
#   ends and when, and gives the unit only where none was chosen (a course
#   recorded in mg/hr and a schedule asked for in mg/m2/hr took its dose
#   step, 250, from the 1,000 mg/hr given, and rounded mg/m2/hr to it;
#   Devin's review of PR 1469).
# @param levelsAsUsed TRUE: the reach-by and hold-to times and the
#   maintenance follow from the time between levels as the engine will use
#   it, which for a repeated unit is the nearest whole number of its doses
#   (tdmScheduleChangeMinutes(): a level every 18 hours of a drug given twice
#   a day is a level a day, and the target was to be reached 54 hours on, not
#   three levels on; the same review).  `levels` is returned as chosen, so
#   that the engine still says what it took it to.  FALSE for the dialogs,
#   whose user sees the reach-by time beside the slider and whose defaults
#   are as they were.
# @param longest the latest hold-to time offered, minutes: the longest plot
#   the app offers (BAYES_MAX_TIME) unless the caller names its own, as for
#   tdmSchedule()
tdmScheduleDefaults <- function(drug, entry, DT, levels, drugDefaults, plotMaximum,
                                given = list(), levelsAsUsed = FALSE,
                                longest = BAYES_MAX_TIME)
{
  longest <- bayesianLongest(longest)
  chosenUnits <- given[["units", exact = TRUE]]
  rows <- if (is.null(DT)) NULL else DT[as.character(DT$Drug) == drug, , drop = FALSE]
  time <- if (is.null(rows)) numeric(0) else suppressWarnings(as.numeric(rows$Time))
  dose <- if (is.null(rows)) numeric(0) else suppressWarnings(as.numeric(rows$Dose))
  offered <- tdmScheduleEntryUnits(entry)
  lastLevel <- if (length(levels)) max(levels) else NA_real_

  # The unit of the drug's latest row it can be scheduled in, else its default
  latest <- if (length(time) && any(!is.na(time))) rows$Units[order(time, decreasing = TRUE)] else character(0)
  units <- intersect(as.character(latest), offered)
  units <- if (length(units)) units[1] else {
    default <- entry$drugDefaults$Default.Units
    if (isTRUE(default %in% offered)) default else if (length(offered)) offered[1] else NA_character_
  }
  if (!is.null(chosenUnits)) units <- chosenUnits

  # From the last level, at the next dose of a schedule running then; with no
  # level, from the drug's latest row (0 for a drug not yet given).  A dose
  # at the level's own time is in the level (the update read it after the
  # dose), so the next dose is the one after it, and a schedule of doses
  # with none running starts at the next whole hour after the level
  # (tdmSchedule() refuses to change a dose at the level's time).
  start <- if (is.finite(lastLevel)) lastLevel else if (any(!is.na(time) & dose > 0, na.rm = TRUE))
    max(time, na.rm = TRUE) else 0
  if (is.finite(lastLevel) && !is.null(rows) && nrow(rows)) {
    sequences <- scheduledSequences(data.frame(Drug = rows$Drug, Time = time, Dose = dose,
                                               Units = as.character(rows$Units)))$sequences
    running <- sequences[sequences$start <= lastLevel & sequences$stop > lastLevel, , drop = FALSE]
    if (nrow(running)) {
      nextDose <- running$start + running$interval * (floor((lastLevel - running$start) /
                                                              running$interval + 1e-9) + 1)
      valid <- nextDose[nextDose < running$stop]
      start <- if (length(valid)) min(valid) else lastLevel
    }
  }
  if (is.finite(lastLevel) && start <= lastLevel + 1e-6) {
    doseThen <- isTRUE(isScheduledUnit(units)) ||
      any(is.finite(time) & abs(time - lastLevel) <= 1e-6 & is.finite(dose) & dose > 0 &
            !isRateUnit(as.character(rows$Units)))
    if (doseThen) start <- MINS_PER_HOUR * (floor(lastLevel / MINS_PER_HOUR + 1e-9) + 1)
  }
  if (!is.null(given[["start", exact = TRUE]])) start <- given[["start", exact = TRUE]]

  # The time between levels, by the unit's route
  halfLife <- tdmScheduleHalfLife(entry)
  every <- tdmScheduleLevelsDefault(units, halfLife)
  if (!is.null(given[["levels", exact = TRUE]])) every <- given[["levels", exact = TRUE]]
  # the time between levels the deadlines are counted in
  used <- every
  if (isTRUE(levelsAsUsed)) {
    whole <- tdmScheduleChangeMinutes(every, units)
    if (is.finite(whole)) used <- whole
  }
  reachBy <- start + 3 * used
  holdTo <- min(max(plotMaximum, reachBy + 4 * used), longest)
  # Near the year's end the hold-to time is held to it: the reach-by time is
  # then the same share of what is left (a weekly schedule from day 350 was
  # to be reached by day 371 and held to day 365; CodeRabbit on PR 1267)
  if (reachBy >= holdTo && holdTo > start) reachBy <- start + (holdTo - start) * 3 / 7
  middle <- ceiling(((reachBy + holdTo) / 2 - start) / used)
  maintenance <- min(start + used * min(max(middle, 1), TDM_SCHEDULE_MAX_SEGMENTS - 1), holdTo)
  if (isTRUE(isScheduledUnit(units))) {
    interval <- scheduleInterval(units)
    maintenance <- start + interval * floor((maintenance - start) / interval + 1e-9)
  }

  # A plan that ends in a stop after the start is a course (a 24-hour
  # infusion of methotrexate stopped at 24 hours): the schedule ends there
  # too, one dose from the start, reached a quarter of the way through what
  # is left ([decision 12] of the design: Claude's defaults)
  course <- FALSE
  later <- which(is.finite(time) & time > start + 1e-6)
  if (length(later)) {
    last <- later[time[later] == max(time[later])]
    last <- last[length(last)]
    if (is.finite(dose[last]) && dose[last] == 0 && as.character(rows$Units[last]) %in% offered) {
      course <- TRUE
      if (is.null(chosenUnits)) units <- as.character(rows$Units[last])
      holdTo <- time[last]
      maintenance <- start
      reachBy <- start + (holdTo - start) / 4
    }
  }
  # A course's area under the curve starts where the administration running
  # at the start began: the first dose after the last stop before the start
  aucFrom <- start
  upto <- which(is.finite(time) & time <= start + 1e-6)
  if (length(upto)) {
    stopped <- upto[is.finite(dose[upto]) & dose[upto] == 0]
    since <- if (length(stopped)) max(time[stopped]) else -Inf
    began <- upto[is.finite(dose[upto]) & dose[upto] > 0 & time[upto] >= since]
    if (length(began)) aucFrom <- min(time[began])
  }

  # The step from the dose in force at the start, not the largest given: the
  # largest is often a loading dose (amiodarone's 1200 mg/day gave a step of
  # 250 mg, which rounded a taper from 600 into 250, 500, 250)
  inUnit <- is.finite(time) & is.finite(dose) & dose > 0 & as.character(rows$Units) %in% units
  before <- inUnit & time <= start + 1e-6
  pick <- if (any(before)) before else inUnit
  inForce <- if (any(pick)) dose[pick][which.max(time[pick])] else numeric(0)
  list(start = start, units = units, levels = every, maintenance = maintenance,
       reachBy = reachBy, holdTo = holdTo,
       target = tdmScheduleTargetDefault(drug, drugDefaults),
       step = tdmScheduleStep(inForce), maxDose = NA_real_, lastLevel = lastLevel,
       halfLife = halfLife, course = course, aucFrom = aucFrom)
}

# What the dialog says when it can offer no drug of the dose table: the
# general rule, then why each drug is not offered, in the order given (the
# measured drugs first).  The rule alone left a clinician with mannitol and
# its levels to work out which part of it mannitol fails (Devin's QA of PR
# 1438); no more than TDM_SCHEDULE_REASONS_SHOWN, a notification being a
# few lines.
TDM_SCHEDULE_REASONS_SHOWN <- 3L
tdmScheduleNoneText <- function(reasons = character(0))
{
  rule <- paste(
    "No drug in the dose table can be given a schedule yet: phase 1 is for drugs",
    "given at a rate or as repeated doses whose concentration is in proportion to the dose.")
  reasons <- unique(as.character(reasons[!is.na(reasons) & nzchar(reasons)]))
  if (length(reasons) == 0) return(rule)
  shown <- utils::head(reasons, TDM_SCHEDULE_REASONS_SHOWN)
  more <- length(reasons) - length(shown)
  paste(c(rule, shown, if (more > 0) sprintf(
    "And %d more %s.", more, ngettext(more, "drug", "drugs"))), collapse = " ")
}

# Why the dialog cannot offer a drug, or NULL: one that is drawn, not an
# inhaled agent nor part of a combination product, with a unit to schedule
# in, and linear in its dose
tdmScheduleDrugProblem <- function(drug, entry)
{
  if (is.null(entry)) return(paste0(drug, " has no model to schedule."))
  if (length(tdmScheduleEntryUnits(entry)) == 0)
    return(paste0(drug, " has no rate or repeated-dose unit to schedule in."))
  tdmScheduleNonlinear(drug, entry)
}
