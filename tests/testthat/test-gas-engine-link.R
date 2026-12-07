# A case moved between GasEngineR and stanpumpR (R/gasEngineLink.R)

liveCase <- function() {
  s <- gasLiveNew(weight = 80, age = 55, height = 180, sex = "female")
  invisible(gasLiveStart(s))
  invisible(gasLiveSet(s, "oxygen", 2, 1))
  invisible(gasLiveSet(s, "air", 0, 1))
  invisible(gasLiveSet(s, "sevoflurane", 2, 2))
  invisible(gasLivePhysiology(s, c(cardiac = 0.5), 4))
  s
}
queryOf <- function(url) sub("^[^?]*", "", url)

test_that("a live session is a stanpumpR link that stanpumpR restores", {
  s <- liveCase()
  url <- gasEngineStanpumpRLink(s, 5, "https://example.org/app/")
  expect_true(startsWith(url, "https://example.org/app/?_inputs_&"))
  rc <- shiny:::RestoreContext$new(queryOf(url))
  expect_true(isBookmarkRestore(rc$values))
  restored <- restoredDoseTable(rc$values$DT, getDrugDefaultsGlobal())
  expect_false(restored$changed)
  DT <- restored$table
  # Every flowmeter and vaporizer used, the ventilator; nitrous oxide and
  # the agents never opened are left out
  expect_setequal(unique(DT$Drug), c("ventilation", "air", "oxygen", "sevoflurane"))
  expect_equal(DT$Dose[DT$Drug == "sevoflurane" & DT$Time == "2"], "2")
  expect_equal(rc$values$doseTableFormat, "minutes/relative")
  ET <- restoredEventTable(rc$values$ET, getEventDefaults(), eventTableInit)$table
  expect_equal(ET$Event, "Physiology")
  expect_equal(physiologyEventDecode(ET$Settings)[["cardiac"]], 0.5)
  inputs <- rc$input$asList()
  expect_equal(inputs$weight, 80)
  expect_equal(inputs$sex, "female")
  expect_gte(inputs$maximum, 35)
})

test_that("what is set after the time shown is left out", {
  s <- liveCase()
  rc <- shiny:::RestoreContext$new(queryOf(gasEngineStanpumpRLink(s, 1.5)))
  expect_false("sevoflurane" %in% rc$values$DT$Drug)
  expect_length(rc$values$ET$Event, 0)
})

test_that("a stanpumpR link is a GasEngineR session, and back again", {
  s <- liveCase()
  back <- gasLiveFromLink(queryOf(gasEngineStanpumpRLink(s, 5)))
  expect_length(back$notes, 0)
  t <- back$session
  expect_equal(t$patient, s$patient)
  expect_equal(t$agent, "sevoflurane")
  expect_equal(t$agents$agent, "sevoflurane")
  # The machine has every flowmeter and vaporizer from time 0
  expect_true(all(gasLiveDrugs() %in% t$DT$Drug[t$DT$Time == 0]))
  key <- function(D) {
    D <- D[order(D$Drug, D$Time), c("Drug", "Time", "Dose", "Units")]
    D <- D[D$Dose > 0 | D$Drug %in% c("ventilation", "air", "oxygen") | D$Time > 0, ]
    rownames(D) <- NULL
    D
  }
  expect_equal(key(t$DT), key(s$DT))
  expect_equal(t$events$Time, 4)
  expect_equal(t$events$cardiac, 0.5)
  # And it runs
  run <- gasLiveStart(t)
  expect_equal(run$kind, "load")
  expect_true(is.list(run$run))
})

test_that("other drugs, clinical events and clock time are left out and said", {
  DT <- data.frame(Drug = c("propofol", "ventilation", "desflurane"), Time = c("0", "0", "3"),
                   Dose = c("2", "6", "6"), Units = c("mg/kg", "L/min (FGC)", "%"))
  ET <- list(Time = c(1, 2), Event = c("Intubation", "Physiology"), Settings = c("", "temperature=34"))
  json <- function(x) utils::URLencode(as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), reserved = TRUE)
  q <- paste0("?_inputs_&weight=60&_values_&DT=", json(as.list(DT)), "&ET=", json(ET),
              "&doseTableFormat=", json("minutes/relative"))
  x <- gasLiveFromLink(q)
  expect_match(paste(x$notes, collapse = " "), "propofol")
  expect_match(paste(x$notes, collapse = " "), "clinical events")
  expect_false("propofol" %in% x$session$DT$Drug)
  expect_equal(x$session$agent, "desflurane")
  expect_equal(x$session$patient$weight, 60)
  expect_equal(x$session$events$temperature, 34)
  # Desflurane is at 0 until the link opens it
  d <- x$session$DT[x$session$DT$Drug == "desflurane", ]
  expect_equal(d$Dose, c(0, 6))
  # In clock time nothing is carried
  q2 <- sub("minutes%2Frelative", "minutes%2Fclock", q)
  y <- gasLiveFromLink(q2)
  expect_match(paste(y$notes, collapse = " "), "clock time")
  expect_false("desflurane" %in% y$session$DT$Drug[y$session$DT$Dose > 0])
})

test_that("an unreadable link is no session, and hostile values are held", {
  expect_null(gasLiveFromLink(""))
  expect_null(gasLiveFromLink("?help=sharing"))
  expect_null(gasLiveFromLink(NA_character_))
  expect_null(gasLiveFromLink(c("a", "b")))
  json <- function(x) utils::URLencode(as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), reserved = TRUE)
  q <- paste0("?_inputs_&weight=1e9&age=%22x%22&sex=%5B1%2C2%5D&_values_&DT=",
              json(list(Drug = c("ventilation", "oxygen"), Time = c("0", "abc"), Dose = c("-5", "2"),
                        Units = c("L/min", "L/min"))),
              "&ET=", json(list(Time = c(-1, 5), Event = c("Physiology", "Physiology"),
                                Settings = c("cardiac=0.5", "cardiac=;;"))))
  x <- gasLiveFromLink(q)
  expect_equal(x$session$patient$weight, GAS_LIVE_PATIENT_LIMITS$weight[2])
  expect_equal(x$session$patient$age, 40)
  expect_equal(x$session$patient$sex, SEX_MALE)
  expect_true(all(x$session$DT$Dose >= 0))
  expect_null(x$session$events)
})
