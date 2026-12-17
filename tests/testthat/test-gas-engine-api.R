# The gas engine's API (Steven L. Shafer, 2026-12-07, after Richard
# Epstein's review: individual parameter values, many runs; R/gasEngineApi.R)

apiTable <- function()
  data.frame(Drug = c("ventilation", "oxygen", "air", "sevoflurane"), Time = 0,
             Dose = c(6.2, 2, 4.2, 2), Units = c("L/min (FGC)", "L/min", "L/min", "%"))

test_that("the library's own values reproduce the run exactly", {
  a <- simulateGases(apiTable(), maximum = 20)
  b <- simulateGases(apiTable(), maximum = 20,
                     parameters = list(V_brain = 6, tg_fat.sevoflurane = 34,
                                       lambda_blood.sevoflurane = GAS_BLOOD_GAS[["sevoflurane"]],
                                       f_brain = 0.76, f_muscle = 0.18, f_fat = 0.06))
  expect_identical(a$results, b$results)
})

test_that("a parameter changes what it should", {
  base <- simulateGases(apiTable(), maximum = 30)
  at <- function(sim, site, t) { r <- sim$results; r <- r[r$Drug == "sevoflurane" & r$Site == site, ]
    stats::approx(r$Time, r$Y, t, ties = "ordered")$y }
  # a more soluble blood: the end-tidal rises more slowly
  sol <- simulateGases(apiTable(), maximum = 30, parameters = c(lambda_blood.sevoflurane = 1.5))
  expect_lt(at(sol, "Alveolar", 5), at(base, "Alveolar", 5))
  # a larger brain fills more slowly
  big <- simulateGases(apiTable(), maximum = 30, parameters = c(V_brain = 12))
  expect_lt(at(big, "Brain", 5), at(base, "Brain", 5))
  # more oxygen consumed: more carbon dioxide produced
  vo2 <- simulateGases(apiTable(), maximum = 30, parameters = c(VO2 = 0.4))
  expect_gt(tail(gasCarbonDioxide(vo2)$PaCO2, 1), tail(gasCarbonDioxide(base)$PaCO2, 1) + 5)
  # a lower MAC: the same agent is more MAC
  mac <- simulateGases(apiTable(), maximum = 30, parameters = c(MAC40.sevoflurane = 1.4))
  m <- function(sim) tail(sim$results$Y[sim$results$Drug == "MAC"], 1)
  expect_gt(m(mac), m(base))
  # a temperature moves a caller's coefficient as it moves the library's
  cold <- gasPropertiesOf(list(temperature = 32,
                               propertyOverrides = list(lambda_blood = c(sevoflurane = 1))))
  expect_gt(cold$lambda_blood[cold$gas == "sevoflurane"], 1)
})

test_that("parameters are checked", {
  expect_error(checkGasParameters(c(V_lung = 3)), "Unknown gas engine parameter")
  expect_error(checkGasParameters(c(V_brain = -1)), "above 0")
  expect_error(checkGasParameters(c(V_brain = Inf)), "finite")
  expect_error(checkGasParameters(c(f_brain = 0.8)), "given together")
  expect_error(checkGasParameters(c(f_brain = 0.8, f_muscle = 0.2, f_fat = 0.2)), "sum to 1")
  expect_error(checkGasParameters(c(deadSpace = 0.9)), "Invalid dead space")
  expect_error(checkGasParameters(list(V_brain = c(1, 2))), "one number")
  expect_error(checkGasParameters(c(1, 2)), "named numbers")
  expect_length(checkGasParameters(NULL), 0)
  expect_true(all(c("V_brain", "deadSpace", "lambda_blood.sevoflurane", "MAC40.desflurane") %in%
                    gasParameterNames()))
})

test_that("a batch runs one row per run, at the times asked for", {
  p <- data.frame(weight = c(70, 90), tg_fat.sevoflurane = c(34, 68), check.names = FALSE)
  x <- simulateGasesBatch(apiTable(), p, times = c(5, 30), step = 1)
  expect_equal(nrow(x), 4)
  expect_equal(x$run, c(1, 1, 2, 2))
  expect_equal(x$Time, c(5, 30, 5, 30))
  expect_true(all(c("sevoflurane.alveolar", "sevoflurane.brain", "MAC", "PETCO2", "PaCO2",
                    "PaO2", "SaO2") %in% names(x)))
  # each row is the single run with its values
  one <- simulateGases(apiTable(), weight = 90, maximum = 30, step = 1,
                       parameters = c(tg_fat.sevoflurane = 68))
  r <- one$results[one$results$Drug == "sevoflurane" & one$results$Site == "Alveolar", ]
  expect_equal(x$sevoflurane.alveolar[4], stats::approx(r$Time, r$Y, 30, ties = "ordered")$y)
  # a failing row is NA, with its error, and the others run
  bad <- data.frame(weight = c(70, 70), V_brain = c(6, -1))
  y <- simulateGasesBatch(apiTable(), bad, times = 5, step = 1)
  expect_false(is.na(y$sevoflurane.alveolar[1]))
  expect_true(is.na(y$sevoflurane.alveolar[2]))
  expect_match(attr(y, "errors")[["2"]], "above 0")
  expect_error(simulateGasesBatch(apiTable(), data.frame(colour = 1), times = 5), "Unknown column")
  expect_error(simulateGasesBatch(apiTable(), data.frame(weight = 70), times = -1), "not negative")
})

test_that("a coarser step is a faster run within a small error", {
  p <- data.frame(weight = 70)
  a <- simulateGasesBatch(apiTable(), p, times = c(1, 5, 30))
  b <- simulateGasesBatch(apiTable(), p, times = c(1, 5, 30), step = 1)
  expect_lt(max(abs(as.matrix(b[, -(1:2)]) / as.matrix(a[, -(1:2)]) - 1)), 1e-3)
})

test_that("the batch reads no end-tidal carbon dioxide without a breath (Devin on PR 1227)", {
  stop30 <- rbind(apiTable(), data.frame(Drug = "ventilation", Time = 30, Dose = 0,
                                         Units = "L/min (FGC)"))
  out <- simulateGasesBatch(stop30, data.frame(weight = 70), times = c(20, 31, 32))
  expect_null(attr(out, "errors"))
  expect_false(is.na(out$PETCO2[out$Time == 20]))
  expect_true(all(is.na(out$PETCO2[out$Time > 30])))
  expect_false(anyNA(out$PaCO2))
  # apnoea throughout: no end-tidal value at all, the rest still read
  none <- apiTable()
  none$Dose[none$Drug == "ventilation"] <- 0
  out <- simulateGasesBatch(none, data.frame(weight = 70), times = c(0.5, 1))
  expect_null(attr(out, "errors"))
  expect_true(all(is.na(out$PETCO2)))
  expect_false(anyNA(out$PaCO2))
})

test_that("a dead space given as a parameter is the run's dead space (Devin on PR 1227)", {
  semi <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                     Dose = c(6, 6, 2), Units = c("L/min", "L/min", "%"))
  a <- simulateGases(semi, maximum = 20, circuit = "semi-closed", deadSpace = 0.4)
  b <- simulateGases(semi, maximum = 20, circuit = "semi-closed", parameters = c(deadSpace = 0.4))
  expect_identical(a$results, b$results)
  a <- simulateGases(apiTable(), maximum = 20, deadSpace = 0.5)
  b <- simulateGases(apiTable(), maximum = 20, parameters = c(deadSpace = 0.5))
  expect_identical(a$results, b$results)
})

test_that("a batch of failed runs keeps its measurement columns (CodeRabbit on PR 1227)", {
  failed <- simulateGasesBatch(apiTable(), data.frame(V_brain = c(-1, -2)), times = 5)
  ok <- simulateGasesBatch(apiTable(), data.frame(V_brain = 6), times = 5)
  expect_identical(names(failed), names(ok))
  expect_true(all(is.na(failed[, setdiff(names(failed), c("run", "Time"))])))
  expect_length(attr(failed, "errors"), 2)
  # a mixed batch is as it was
  mixed <- simulateGasesBatch(apiTable(), data.frame(V_brain = c(-1, 6)), times = 5)
  expect_identical(names(mixed), names(ok))
  expect_equal(mixed$sevoflurane.alveolar[2], ok$sevoflurane.alveolar)
})

test_that("a run of no length is read at its one sample (CodeRabbit on PR 1227)", {
  at0 <- simulateGasesBatch(apiTable(), data.frame(weight = 70), times = 0)
  longer <- simulateGasesBatch(apiTable(), data.frame(weight = 70), times = c(0, 1))
  expect_equal(at0$sevoflurane.alveolar, 0)
  expect_equal(at0$MAC, 0)
  expect_equal(at0$PaCO2, longer$PaCO2[1], tolerance = 1e-6)
  expect_equal(at0$oxygen.alveolar, longer$oxygen.alveolar[1], tolerance = 1e-6)
})

test_that("in GasMan's mode a failed batch has the columns a successful one has (Devin on PR 1232)", {
  semi <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                     Dose = c(6, 6, 2), Units = c("L/min", "L/min", "%"))
  for (mode in list(list(volumeConversion = FALSE), list(circuit = "semi-closed"))) {
    ok <- do.call(simulateGasesBatch, c(list(semi, data.frame(V_brain = 6), times = 5), mode))
    failed <- do.call(simulateGasesBatch, c(list(semi, data.frame(V_brain = -1), times = 5), mode))
    expect_identical(names(failed), names(ok))
    expect_silent(rbind(ok, failed))
  }
})
