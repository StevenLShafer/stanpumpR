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

test_that("other drugs, clinical events and clock time are kept aside or left out and said", {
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

# Devin's round-3 soak audit, finding 3 (2026-12-13): a case carried to
# GasEngineR and back lost its intravenous drugs and clinical events without
# a word. They are kept aside and go back with the case, at every time, and
# a reload of the GasEngineR tab keeps them too.
test_that("the drugs and clinical events GasEngineR does not run go back with the case", {
  DT <- data.frame(Drug = c("propofol", "propofol", "ventilation", "sevoflurane", "fentanyl"),
                   Time = c("0", "900", "0", "3", "20"),
                   Dose = c("2", "100", "6", "2", "1.5"),
                   Units = c("mg/kg", "mcg/kg/min", "L/min (FGC)", "%", "mcg/kg"))
  ET <- list(Time = c(1, 2), Event = c("Intubation", "Physiology"), Settings = c("", "temperature=34"))
  json <- function(x) utils::URLencode(as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), reserved = TRUE)
  q <- paste0("?_inputs_&weight=60&_values_&DT=", json(as.list(DT)), "&ET=", json(ET),
              "&doseTableFormat=", json("minutes/relative"))
  x <- gasLiveFromLink(q)
  expect_match(paste(x$notes, collapse = " "), "propofol, fentanyl are kept aside")
  expect_match(paste(x$notes, collapse = " "), "clinical events are kept aside")
  # the live case runs the gases alone
  expect_false(any(c("propofol", "fentanyl") %in% x$session$DT$Drug))
  back <- function(link) {
    f <- gasLinkFields(sub("^[^?]*", "", link))
    list(DT = as.data.frame(jsonlite::fromJSON(f$values$DT), stringsAsFactors = FALSE),
         ET = jsonlite::fromJSON(f$values$ET))
  }
  # back to stanpumpR at 10 minutes: every propofol and fentanyl row, the
  # later ones included, as they came
  b <- back(gasEngineStanpumpRLink(x$session, 10))
  iv <- b$DT[b$DT$Drug %in% c("propofol", "fentanyl"), ]
  expect_equal(iv$Drug, c("propofol", "fentanyl", "propofol"))
  expect_equal(iv$Time, c("0", "20", "900"))
  expect_equal(iv$Dose, c("2", "1.5", "100"))
  expect_equal(iv$Units, c("mg/kg", "mcg/kg", "mcg/kg/min"))
  expect_true("sevoflurane" %in% b$DT$Drug)
  expect_equal(b$ET$Event, c("Intubation", "Physiology"))
  expect_equal(b$ET$Time, c(1, 2))
  # what stanpumpR reads back holds them
  r <- restoredDoseTable(jsonlite::fromJSON(gasLinkFields(sub("^[^?]*", "",
         gasEngineStanpumpRLink(x$session, 10)))$values$DT), getDrugDefaultsGlobal())
  expect_false(isTRUE(r$changed))
  expect_true(all(c("propofol", "fentanyl") %in% r$table$Drug))
  # a reload of the GasEngineR tab keeps them aside
  y <- gasLiveFromLink(gasLiveCaseQuery(x$session), local = TRUE)
  expect_equal(nrow(y$session$carried$DT), 3)
  expect_equal(y$session$carried$ET$Event, "Intubation")
  # a new case carries nothing
  expect_null(gasLiveNew()$carried)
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

# Devin's review of PR 1209
linkOf <- function(DT, ET = NULL, inputs = list(weight = 70, weightUnit = 1)) {
  enc <- function(x) utils::URLencode(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA)),
                                      reserved = TRUE)
  values <- list(DT = enc(DT), doseTableFormat = enc("minutes/relative"))
  if (!is.null(ET)) values$ET <- enc(ET)
  paste0("?_inputs_&", paste(names(inputs), vapply(inputs, enc, ""), sep = "=", collapse = "&"),
         "&_values_&", paste(names(values), unlist(values), sep = "=", collapse = "&"))
}

test_that("a case on oxygen alone is not given the starting air", {
  DT <- list(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = c("0", "0", "0"),
             Dose = c("6.2", "2", "2"), Units = c(GAS_VENTILATION_FGC_UNITS, "L/min", "%"))
  s <- gasLiveFromLink(linkOf(DT))$session
  at0 <- s$DT[s$DT$Time == 0, ]
  expect_equal(at0$Dose[at0$Drug == "air"], 0)
  expect_equal(at0$Dose[at0$Drug == "oxygen"], 2)
  expect_equal(sum(at0$Dose[at0$Drug %in% GAS_LIVE_FLOWS]), 2)
})

test_that("the fat-free-mass switch goes both ways, off for a link made without it", {
  s <- gasLiveNew(weight = 120, adjustToFFM = FALSE)
  rc <- shiny:::RestoreContext$new(queryOf(gasEngineStanpumpRLink(s, 0)))
  expect_false(rc$input$asList()$adjustToFFM)
  expect_false(gasLiveFromLink(queryOf(gasEngineStanpumpRLink(s, 0)))$session$patient$adjustToFFM)
  on <- gasLiveNew(weight = 120)
  expect_true(gasLiveFromLink(queryOf(gasEngineStanpumpRLink(on, 0)))$session$patient$adjustToFFM)
  DT <- list(Drug = "ventilation", Time = "0", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)
  expect_false(gasLiveFromLink(linkOf(DT))$session$patient$adjustToFFM)
  # and the engine is given it
  seen <- NULL
  local_mocked_bindings(simulateGases = function(...) { seen <<- list(...)$adjustToFFM; stop("x") })
  try(gasLiveSimulate(s, 0, 1), silent = TRUE)
  expect_false(seen)
})

test_that("a ventilator change keeps the unit in force, after a link switches it", {
  DT <- list(Drug = c("ventilation", "air", "ventilation"), Time = c("0", "0", "5"),
             Dose = c("6.2", "6.2", "5"), Units = c(GAS_VENTILATION_FGC_UNITS, "L/min", "L/min"))
  s <- gasLiveFromLink(linkOf(DT))$session
  expect_equal(gasLiveVentilationUnits(s$DT, 3), GAS_VENTILATION_FGC_UNITS)
  expect_equal(gasLiveVentilationUnits(s$DT, 8), "L/min")
  s$end <- 20
  local_mocked_bindings(gasLiveRun = function(s, from, to) list())
  invisible(gasLiveSet(s, "ventilation", 6, 8))
  expect_equal(s$DT$Units[s$DT$Drug == "ventilation" & s$DT$Time == 8], "L/min")
  # two rows at one time: the later in the table, as the engine reads them
  D <- data.frame(Drug = "ventilation", Time = c(0, 0), Dose = 1,
                  Units = c("L/min", GAS_VENTILATION_FGC_UNITS))
  expect_equal(gasLiveVentilationUnits(D, 0), GAS_VENTILATION_FGC_UNITS)
})

test_that("Apply changes only the controls moved, the rest as in force", {
  inForce <- physiologyEventNormal()
  inForce[c("temperature", "respiratoryQuotient", "altitude")] <- c(34, 0.9, 6500)
  shown <- gasLiveControlValues(inForce)
  # the slider holds altitude to its range and every value to its step
  expect_equal(shown[["gasAltitude"]], 6500)
  controls <- as.list(shown)
  controls$gasCardiac <- 0.5
  out <- gasLiveAppliedSettings(inForce, controls, shown)
  expect_equal(out[["cardiac"]], 0.5)
  expect_equal(out[["temperature"]], 34)
  expect_equal(out[["respiratoryQuotient"]], 0.9)
  expect_equal(out[["altitude"]], 6500)
  # a value off a slider's step is kept unless the slider is moved
  inForce[["haemoglobin"]] <- 12.3
  shown <- gasLiveControlValues(inForce)
  controls <- as.list(shown)
  expect_equal(gasLiveAppliedSettings(inForce, controls, shown)[["haemoglobin"]], 12.3)
  controls$gasShunt <- 30
  expect_equal(gasLiveAppliedSettings(inForce, controls, shown)[["shunt"]], 0.3)
})

test_that("the app shows an imported case's physiology, and Apply keeps it", {
  s <- gasLiveNew()
  invisible(gasLivePhysiology(s, c(temperature = 34, haemoglobin = 12.3), 0))
  imported <- gasLiveFromLink(queryOf(gasEngineStanpumpRLink(s, 5)))
  applied <- NULL
  with_mocked_bindings(
    gasLiveFromLink = function(query) imported,
    gasLiveStart = function(s, at = 0) NULL,
    gasLivePhysiology = function(s, settings, T, ieRatio = NULL) { applied <<- settings; NULL },
    shiny::testServer(gasEngineServer, {
      session$setInputs(gasReady = 1)
      # the controls as the panel now shows the imported event, but for
      # cardiac output; the haemoglobin, 12.3, is shown on the slider's step
      session$setInputs(gasCardiac = 0.5, gasTemperature = 34, gasAltitude = 0,
                        gasHaemoglobin = 12.5, gasMetabolism = 1, gasShunt = 10,
                        gasEndobronchial = FALSE)
      session$setInputs(gasApplyAt = list(time = 600))
      expect_equal(applied[["cardiac"]], 0.5)
      expect_equal(applied[["temperature"]], 34)
      expect_equal(applied[["haemoglobin"]], 12.3)
    }))
})

# CodeRabbit's review of PR 1209
test_that("a link's unreadable rows and tables are left out and said", {
  # a dose table that is not JSON is no case
  expect_null(gasLiveFromLink("?_inputs_&weight=70&_values_&DT=%7Bnot%20json"))
  # a row without a unit is not run, as stanpumpR does not run it
  DT <- list(Drug = c("ventilation", "oxygen", "oxygen"), Time = c("0", "0", "5"),
             Dose = c("6.2", "2", "4"), Units = c(GAS_VENTILATION_FGC_UNITS, "L/min", ""))
  s <- gasLiveFromLink(linkOf(DT))$session
  expect_false(any(s$DT$Drug == "oxygen" & s$DT$Time == 5))
  # an event table whose columns differ in length
  DT <- list(Drug = "ventilation", Time = "0", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)
  ET <- list(Time = c(0, 10), Event = c("Physiology", "Physiology"),
             Settings = physiologyEventEncode(c(cardiac = 0.5)))
  out <- gasLiveFromLink(linkOf(DT, ET))
  expect_equal(nrow(out$session$events), 1)
  expect_match(out$notes, "event table could not be read", all = FALSE)
})

test_that("the GasEngineR link goes only to https, or to this machine", {
  expect_true(gasEngineUrlAccepted("https://gas.example/"))
  expect_true(gasEngineUrlAccepted("http://127.0.0.1:4321/"))
  expect_true(gasEngineUrlAccepted("http://localhost:4321"))
  expect_false(gasEngineUrlAccepted("http://gas.example/"))
  expect_false(gasEngineUrlAccepted("http://localhost.evil.example/"))
  expect_false(gasEngineUrlAccepted("http://localhost:x@external.example/"))
  expect_false(gasEngineUrlAccepted("http://localhost:80@external.example/"))
  expect_false(gasEngineUrlAccepted("javascript:alert(1)"))
  expect_false(gasEngineUrlAccepted(NULL))
  expect_false(gasEngineUrlAccepted(c("https://a/", "https://b/")))
})

test_that("app.js carries the bookmark as the query, before a fragment, and only a bookmark", {
  skip_if(Sys.which("node") == "")
  js <- readLines(system.file("www", "app.js", package = "stanpumpR"))
  start <- grep("^function gasEngineHref", js)
  end <- start + which(js[start:length(js)] == "}")[1] - 1
  f <- tempfile(fileext = ".js")
  writeLines(c("var window = {location: {search: process.argv[2]}};",
               js[start:end],
               "var a = {getAttribute: function() { return process.argv[3]; }};",
               "console.log(String(gasEngineHref(a)));"), f)
  run <- function(search, base) system2("node", c(f, shQuote(search), shQuote(base)), stdout = TRUE)
  expect_equal(run("?_inputs_&_values_&DT=x", "https://gas.example/app/#live"),
               "https://gas.example/app/?_inputs_&_values_&DT=x#live")
  expect_equal(run("?debug=1", "https://gas.example/"), "null")
  expect_equal(run("?_inputs_&_values_&DT=x", "http://gas.example/"), "null")
  expect_equal(run("?_inputs_&_values_&DT=x", "http://localhost:x@external.example/"), "null")
  expect_equal(run("?_inputs_&_values_&DT=x", "https://user@gas.example/"), "null")
  expect_equal(run("?_inputs_&_values_&DT=x", "http://127.0.0.1:4321/"),
               "http://127.0.0.1:4321/?_inputs_&_values_&DT=x")
})

test_that("the I:E ratio goes with a case both ways", {
  s <- gasLiveNew()
  s$ieRatio <- 3
  q <- queryOf(gasEngineStanpumpRLink(s, 0))
  rc <- shiny:::RestoreContext$new(q)
  expect_equal(ieRatioFromInput(rc$values$ieRatio), 3)
  expect_equal(gasLiveFromLink(q)$session$ieRatio, 3)
  # an older link's control, and an unreadable value
  DT <- list(Drug = "ventilation", Time = "0", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)
  expect_equal(gasLiveFromLink(linkOf(DT, inputs = list(weight = 70, physiology_ie = 4)))$session$ieRatio, 4)
  expect_equal(gasLiveFromLink(linkOf(DT, inputs = list(weight = 70, physiology_ie = 7)))$session$ieRatio,
               GAS_IE_DEFAULT)
  # a JSON object holding an array (CodeRabbit on PR 1210)
  bad <- linkOf(DT, inputs = list(weight = 70, physiology_ie = list(a = c(3, 4))))
  expect_equal(gasLiveFromLink(bad)$session$ieRatio, GAS_IE_DEFAULT)
  expect_equal(ieRatioFromInput(list(a = c(3, 4))), GAS_IE_DEFAULT)
  expect_equal(ieRatioFromInput(list(3)), 3)
})

# Step 7: the case kept across a reload
test_that("the case the page keeps is the whole case, and opens as it was", {
  s <- gasLiveNew(weight = 80, adjustToFFM = FALSE)
  s$end <- 60
  local_mocked_bindings(gasLiveRun = function(s, from, to) { s$end <- 100; list() })
  invisible(gasLiveSet(s, "oxygen", 2, 1))
  invisible(gasLiveSet(s, "isoflurane", 1, 10))
  invisible(gasLivePhysiology(s, c(temperature = 35), 20, ieRatio = 3))
  invisible(gasLiveSet(s, "ventilation", 5, 40))
  q <- gasLiveCaseQuery(s)
  expect_true(startsWith(q, "?_inputs_&"))
  t <- gasLiveFromLink(q)$session
  expect_equal(t$patient, s$patient)
  expect_equal(t$agent, "isoflurane")
  expect_equal(t$ieRatio, 3)
  expect_equal(t$events$temperature, 35)
  expect_equal(t$events$Time, 20)
  # every row, the last change at 40 minutes included
  key <- function(D) { D <- D[D$Dose > 0, c("Drug", "Time", "Dose", "Units")]
                       D <- D[order(D$Drug, D$Time), ]; rownames(D) <- NULL; D }
  expect_equal(key(t$DT), key(s$DT))
  # a kept agent that is not an agent is not taken
  bad <- sub("gasAgent=[^&]*", "gasAgent=%22propofol%22", q)
  expect_equal(gasLiveFromLink(bad)$session$agent, "isoflurane")
})

# Devin's review of PR 1212: the agent timeline survives the reload, so a
# rewind after it draws the agent of that time
test_that("a reloaded case keeps its volatile agent", {
  # one volatile for the case (Shafer, 2026-12-10), drawn from 0
  s <- gasLiveNew()
  s$end <- 60
  local_mocked_bindings(gasLiveRun = function(s, from, to) { s$end <- 100; list() })
  invisible(gasLiveSet(s, "desflurane", 6, 5))
  expect_equal(s$agent, "desflurane")
  t <- gasLiveFromLink(gasLiveCaseQuery(s), local = TRUE)$session
  expect_equal(t$agents, s$agents)
  expect_equal(t$agent, "desflurane")
  # rewound to 4 minutes, before the vaporizer opened, it still draws
  # desflurane until another is chosen
  t$end <- 60
  invisible(gasLiveSet(t, "oxygen", 3, 4))
  expect_equal(t$agent, "desflurane")
  # a stanpumpR link, which carries no timeline, starts on one agent
  expect_equal(nrow(gasLiveFromLink(sub("^[^?]*", "", gasEngineStanpumpRLink(s, 10, base = "")))$session$agents), 1)
  # an unreadable timeline is not taken
  expect_null(gasLiveAgentTimeline(list(Time = c(0, 5), agent = c("sevoflurane", "propofol"))))
  expect_null(gasLiveAgentTimeline(list(Time = c(1, 5), agent = c("sevoflurane", "desflurane"))))
  expect_null(gasLiveAgentTimeline(list(Time = c(0, -5), agent = c("sevoflurane", "desflurane"))))
  expect_null(gasLiveAgentTimeline("sevoflurane"))
})

# Devin's review of PR 1212: the tab's own case keeps more rows than the dose
# grid's 499, and a live case refuses a setting past its own limit
test_that("a reloaded case keeps every row the live case held", {
  s <- gasLiveNew()
  s$end <- 700
  local_mocked_bindings(gasLiveRun = function(s, from, to) { s$end <- 720; list() })
  extra <- data.frame(Drug = "oxygen", Time = seq(0.5, by = 0.5, length.out = 600),
                      Dose = 2, Units = "L/min", stringsAsFactors = FALSE)
  extra$Dose[600] <- 0.5
  s$DT <- rbind(s$DT, extra)
  q <- gasLiveCaseQuery(s)
  local <- gasLiveFromLink(q, local = TRUE)$session
  oxygen <- local$DT[local$DT$Drug == "oxygen", ]
  expect_equal(utils::tail(oxygen$Dose, 1), 0.5)
  expect_equal(nrow(local$DT), nrow(s$DT))
  # a stanpumpR link keeps the grid's limit, and says so
  linked <- gasLiveFromLink(q)
  expect_lt(nrow(linked$session$DT), nrow(s$DT))
  expect_true(any(grepl("could not be read", linked$notes)))
  # the live case's own limit
  local_mocked_bindings(GAS_LIVE_MAX_ROWS = 10L)
  expect_error(gasLiveSet(s, "oxygen", 1, 650), "at most 10 settings")
})

test_that("a case restored at a time is run to it and shown there", {
  s <- gasLiveNew()
  to <- NULL
  local_mocked_bindings(gasLiveRun = function(s, from, t) { to <<- t; s$end <- t; list(run = list()) })
  out <- gasLiveStart(s, 25)
  expect_equal(to, 25 + s$horizon)
  expect_equal(out$seek, 25)
  expect_equal(out$kind, "load")
  out <- gasLiveStart(s, NA)
  expect_null(out$seek)
  expect_equal(to, s$horizon)
  invisible(gasLiveStart(s, 1e9))
  expect_equal(to, GAS_LIVE_MAX_MINUTES + s$horizon)
})

test_that("the app keeps the case, and opens a kept case where it was", {
  s <- gasLiveNew(weight = 90)
  kept <- gasLiveCaseQuery(s)
  msgs <- list(); started <- NULL
  with_mocked_bindings(
    gasLiveStart = function(s, at = 0) { started <<- list(weight = s$patient$weight, at = at); list(run = list(), kind = "load") },
    shiny::testServer(gasEngineServer, {
      session$sendCustomMessage <- function(type, message) msgs[[length(msgs) + 1]] <<- list(type, message)
      session$setInputs(gasReady = list(at = 1, query = kept, t = 1500))
      expect_equal(started$weight, 90)
      expect_equal(started$at, 25)
      types <- vapply(msgs, `[[`, "", 1)
      expect_true("gas-case" %in% types)
      q <- msgs[[which(types == "gas-case")[1]]][[2]]$query
      expect_equal(gasLiveFromLink(q)$session$patient$weight, 90)
    }))
  # an unreadable kept case is no case: the inputs' patient starts
  with_mocked_bindings(
    gasLiveStart = function(s, at = 0) { started <<- list(weight = s$patient$weight, at = at); list(run = list(), kind = "load") },
    shiny::testServer(gasEngineServer, {
      session$setInputs(gasWeight = 60)
      session$setInputs(gasReady = list(at = 1, query = "?garbage", t = 1500))
      expect_equal(started$weight, 60)
      expect_equal(started$at, 0)
    }))
})

# CodeRabbit on PR 1212: the limit counts the table the change leaves, and a
# reloaded case's physiology panel shows the settings in force where it opens
test_that("the row limit counts the table the change leaves", {
  local_mocked_bindings(gasLiveRun = function(s, from, to) { s$end <- 100; list() },
                        GAS_LIVE_MAX_ROWS = 9L)
  s <- gasLiveNew()          # 7 rows at 0
  s$end <- 100
  invisible(gasLiveSet(s, "oxygen", 1, 5))           # 8
  invisible(gasLiveSet(s, "air", 1, 5))              # 9: the limit, accepted
  invisible(gasLiveSet(s, "air", 2, 5))              # replaces air at 5: still 9
  expect_equal(nrow(s$DT), 9)
  expect_error(gasLiveSet(s, "nitrousOxide", 1, 5), "at most 9 settings")
  # a change before them drops them first
  invisible(gasLiveSet(s, "oxygen", 2, 3))
  expect_equal(nrow(s$DT), 8)
})

test_that("a reloaded case shows the physiology in force where it opens", {
  s <- gasLiveNew()
  s$end <- 60
  local_mocked_bindings(gasLiveRun = function(s, from, to) { s$end <- 100; list() })
  invisible(gasLivePhysiology(s, c(temperature = 35), 20))
  kept <- gasLiveCaseQuery(s)
  real <- gasLiveControlValues
  panel <- list()
  with_mocked_bindings(
    gasLiveStart = function(s, at = 0) list(run = list(), kind = "load", seek = at),
    gasLiveControlValues = function(event) { panel[[length(panel) + 1]] <<- event; real(event) },
    shiny::testServer(gasEngineServer, {
      session$setInputs(gasReady = list(at = 1, query = kept, t = 1500))
    }))
  expect_equal(panel[[length(panel)]][["temperature"]], 35)
  # a fresh case still opens on the panel at time 0
  panel <- list()
  with_mocked_bindings(
    gasLiveStart = function(s, at = 0) list(run = list(), kind = "load", seek = if (at > 0) at else NULL),
    gasLiveControlValues = function(event) { panel[[length(panel) + 1]] <<- event; real(event) },
    shiny::testServer(gasEngineServer, {
      session$setInputs(gasReady = list(at = 1, query = kept, t = 0))
    }))
  expect_equal(panel[[length(panel)]][["temperature"]], 37)
})

# CodeRabbit on PR 1212: between a fresh run posted to the frame and the frame
# loading it, the page's poll must not keep the old run's time for the new case
test_that("gas-engine.js keeps the new case's time while the frame loads it", {
  skip_if(Sys.which("node") == "")
  js <- system.file("www", "gas-engine.js", package = "stanpumpR")
  f <- tempfile(fileext = ".js")
  writeLines(c(
    "var store = {}, ticks = [], handlers = {}, posted = [];",
    "var sessionStorage = { getItem: k => k in store ? store[k] : null, setItem: (k, v) => { store[k] = v; } };",
    "var A = { id: 'A' }, B = { id: 'B' };",
    "var player = { run: A, T: 600, pause() {}, seek() {} };",
    "var frameEl = { getAttribute: () => 'tok', contentWindow: { Player: player, postMessage: m => posted.push(m) } };",
    "var location = { origin: 'o', search: '?x' };",
    "var window = { addEventListener() {}, Shiny: {} };",
    "var document = { getElementById: () => frameEl };",
    "var setInterval = fn => ticks.push(fn);",
    "var Shiny = { addCustomMessageHandler: (n, h) => { handlers[n] = h; }, setInputValue() {} };",
    "var $ = () => ({ on: function () { var fn = arguments[arguments.length - 1]; if (arguments[0] === 'shiny:connected') fn(); } });",
    readLines(js),
    "var kept = () => JSON.parse(store.gasEngineCase);",
    "handlers['gas-case']({ token: 'tok', query: '?new', t: 0 });",
    "ticks.forEach(t => t());",
    "var caseFirst = JSON.parse(store.gasEngineCase).t;",
    "handlers['gas-run']({ token: 'tok', kind: 'load', run: {} });",
    "ticks.forEach(t => t());",
    "var before = kept().t;",
    "player.run = B; player.T = 5;",
    "ticks.forEach(t => t());",
    "console.log(caseFirst + ' ' + before + ' ' + kept().t + ' ' + kept().query + ' ' + posted[0].type);"), f)
  # the case carries its own start, before any run arrives (a connection
  # lost between the two messages), a poll between the two messages keeps
  # it, and so does one after the run until the frame shows the new run
  expect_equal(system2("node", f, stdout = TRUE), "0 0 5 ?new stanpumpR-viewer-run")
})

test_that("a case loaded afresh is sent with the time it opens at", {
  msgs <- list()
  with_mocked_bindings(
    gasLiveStart = function(s, at = 0) list(run = list(), kind = "load", seek = 7),
    shiny::testServer(gasEngineServer, {
      session$sendCustomMessage <- function(type, message) msgs[[length(msgs) + 1]] <<- list(type, message)
      session$setInputs(gasReady = 1)
    }))
  case <- Filter(function(m) m[[1]] == "gas-case", msgs)[[1]][[2]]
  expect_equal(case$t, 420)
})

# Step 12 (Steven L. Shafer, 2026-12-07): a link of GasEngineR's own
test_that("a shared link opens the case to the time shown, at that time", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 1)
  gasLiveSet(s, "oxygen", 2, 3)
  gasLivePhysiology(s, c(temperature = 35), 4)
  gasLiveSet(s, "sevoflurane", 3, 8)
  url <- gasEngineShareLink(s, 5, "https://gas.example.org/")
  expect_match(url, "^https://gas\\.example\\.org/\\?_inputs_")
  x <- gasLiveFromAddress(sub("^[^?]*", "", url))
  expect_equal(x$at, 5)
  expect_null(x$case)
  dt <- x$session$DT
  # the setting at 8 minutes, past the time shown, is not in it
  expect_equal(dt$Dose[dt$Drug == "sevoflurane" & dt$Time > 0], 2)
  expect_false(any(dt$Time > 5))
  expect_equal(x$session$events$Time, 4)
  expect_equal(x$session$events$temperature, 35)
  # the time is held to the case and read as untrusted
  for (bad in c("-3", "\"x\"", "1e9", "NaN"))
    expect_true(gasLiveFromAddress(sub("gasAt=[^&]*", paste0("gasAt=", utils::URLencode(bad, reserved = TRUE)),
                                       sub("^[^?]*", "", url)))$at %in% c(0, GAS_LIVE_MAX_MINUTES))
})

test_that("a teaching case's own link opens it", {
  x <- gasLiveFromAddress("?case=endobronchial-intubation")
  expect_equal(x$case, "endobronchial-intubation")
  expect_equal(x$session$events$Time, c(20, 30))
  # one that is not a GasEngineR case opens no case, and says so (Gemini's
  # GasEngineR audit, G5-04)
  for (id in c("propofol-bolus", "no-such-case")) {
    x <- gasLiveFromAddress(paste0("?case=", id))
    expect_null(x$session)
    expect_match(x$notes, "no teaching case")
  }
  expect_null(gasLiveFromAddress(NA_character_))
  expect_null(gasLiveFromAddress(c("?a", "?b")))
})

test_that("GasEngineR's own address comes from the session's client data", {
  expect_equal(gasEngineOwnAddress(list(url_protocol = "https:", url_hostname = "gas.example.org",
                                        url_port = "", url_pathname = "/gasengine/")),
               "https://gas.example.org/gasengine/")
  expect_equal(gasEngineOwnAddress(list(url_protocol = "http:", url_hostname = "127.0.0.1",
                                        url_port = "4321", url_pathname = "/")),
               "http://127.0.0.1:4321/")
  expect_null(gasEngineOwnAddress(list()))
})

test_that("Copy a link to this case sends the page a link to GasEngineR", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE),
                        gasEngineOwnAddress = function(...) "https://gas.example.org/")
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    run <- Filter(function(m) m$type == "gas-run", sent)
    g <- run[[length(run)]]$message$generation
    # one read from a run the page no longer shows is dropped (CodeRabbit on
    # PR 1217)
    session$setInputs(gasShareAt = list(time = 120, generation = g - 1, at = 1))
    expect_length(Filter(function(m) m$type == "gas-share", sent), 0)
    session$setInputs(gasShareAt = list(time = 120, generation = g, at = 2))
    share <- Filter(function(m) m$type == "gas-share", sent)
    expect_length(share, 1)
    expect_match(share[[1]]$message$url, "gasAt=2", fixed = TRUE)
    expect_match(share[[1]]$message$url, "^https?://")
  })
})

test_that("a shared link reopens on the case's volatile agent (Devin's review of PR 1217)", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "nitrousOxide", 2, 1)
  gasLiveSet(s, "desflurane", 6, 2)
  gasLiveSet(s, "desflurane", 0, 4)
  expect_equal(s$agent, "desflurane")
  later <- gasLiveFromAddress(sub("^[^?]*", "", gasEngineShareLink(s, 6, "https://g.example/")))
  expect_equal(later$session$agent, "desflurane")
  expect_equal(later$session$agents$agent, "desflurane")
  # a stanpumpR table with two volatile agents keeps the first, and says so
  DT <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane", "isoflurane"), Time = c(0, 0, 1, 5),
                   Dose = c(6.2, 6, 2, 1), Units = c("L/min (FGC)", "L/min", "%", "%"))
  t <- gasLiveNew()
  note <- gasLiveTakeTable(t, DT)
  expect_match(note, "one volatile agent")
  expect_false("isoflurane" %in% t$DT$Drug[t$DT$Dose > 0])
  expect_equal(t$agent, "sevoflurane")
  # a link only to http elsewhere is not made (gasEngineUrlAccepted())
  expect_false(gasEngineUrlAccepted("http://gas.example.org/"))
  expect_true(gasEngineUrlAccepted("http://127.0.0.1:4321/"))
})

test_that("the top bar links to GasEngineR beside the Simulator, where an address is set", {
  ui <- function() as.character(htmltools::renderTags(app_ui()(list()))$html)
  old <- .sprglobals$config
  on.exit(.sprglobals$config <- old, add = TRUE)
  .sprglobals$config <- modifyList(DEFAULT_CONFIG, list(gas_engine_url = NULL))
  html <- ui()
  expect_no_match(html, "gasEngineNav", fixed = TRUE)
  expect_match(html, "Single Paper Review", fixed = TRUE)
  .sprglobals$config <- modifyList(DEFAULT_CONFIG, list(gas_engine_url = "https://gasenginer.io/"))
  html <- ui()
  expect_match(html, "id=\"gasEngineNav\"[^>]*href=\"https://gasenginer.io/\"[^>]*target=\"_blank\"")
  # not a tab: Bootstrap takes a .nav-link for one (Devin on PR 1230)
  expect_no_match(html, "<a[^>]*id=\"gasEngineNav\"[^>]*nav-link|<a[^>]*nav-link[^>]*id=\"gasEngineNav\"")
  # after the Simulator, before Single Paper Review
  at <- function(x) regexpr(x, html, fixed = TRUE)
  expect_lt(at("data-value=\"Simulator\""), at("id=\"gasEngineNav\""))
  expect_lt(at("id=\"gasEngineNav\""), at("data-value=\"Single Paper Review\""))
  # an address that is not https is not linked
  .sprglobals$config <- modifyList(DEFAULT_CONFIG, list(gas_engine_url = "javascript:alert(1)"))
  expect_no_match(ui(), "gasEngineNav", fixed = TRUE)
})

# Codex's GasEngineR audit (round 7), each test failing on 3f42745e
test_that("G7-01: a link's setting past the machine's limit is left out and said", {
  DT <- list(Drug = c("ventilation", "oxygen", "oxygen"), Time = c("0", "0", "5"),
             Dose = c("6.2", "2", "1e9"), Units = c(GAS_VENTILATION_FGC_UNITS, "L/min", "L/min"))
  out <- gasLiveFromLink(linkOf(DT))
  expect_false(any(out$session$DT$Dose > 15))
  expect_match(out$notes, "past the machine's limits: oxygen", all = FALSE)
})

test_that("G5-02: a reload of GAS_LIVE_MAX_ROWS rows is held to it, the starting rows counted", {
  n <- GAS_LIVE_MAX_ROWS
  DT <- list(Drug = rep("oxygen", n), Time = as.character(seq(0, by = 0.1, length.out = n)),
             Dose = rep(c("1", "2"), length.out = n), Units = rep("L/min", n))
  out <- gasLiveFromLink(linkOf(DT), local = TRUE)
  expect_equal(nrow(out$session$DT), GAS_LIVE_MAX_ROWS)
  expect_match(out$notes, "at most 5000 settings", all = FALSE)
})

test_that("G7-02: a link's event table is held to stanpumpR's limits", {
  DT <- list(Drug = "ventilation", Time = "0", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)
  n <- 200
  ET <- list(Time = seq(0, by = 0.1, length.out = n), Event = rep("Physiology", n),
             Settings = rep(physiologyEventEncode(c(cardiac = 0.5)), n))
  out <- gasLiveFromLink(linkOf(DT, ET))
  expect_equal(nrow(out$session$events), PHYSIOLOGY_EVENT_MAX)
  expect_match(out$notes, "at most 100 rows", all = FALSE)
  expect_match(out$notes, "at most 50 physiology events", all = FALSE)
})

test_that("G3-01: Start again says which patient fields were held", {
  p <- list(weight = 250, height = 170, age = 40)
  expect_equal(gasLivePatientHeld(list(gasWeight = 300, gasHeight = 170, gasAge = 40), p), "weight 250 kg")
  expect_length(gasLivePatientHeld(list(gasWeight = 250, gasHeight = 170, gasAge = 40), p), 0)
  expect_equal(gasLivePatientHeld(list(gasWeight = NA, gasHeight = 170, gasAge = 40),
                                  list(weight = 70, height = 170, age = 40)), "weight 70 kg")
})

# Codex's GasEngineR audit (round 7), G5-01: Copy a link, Apply and Open in
# stanpumpR, clicked while a new case loads, read the old case's time
test_that("gas-engine.js holds the case actions while a new case loads", {
  skip_if(Sys.which("node") == "")
  js <- system.file("www", "gas-engine.js", package = "stanpumpR")
  f <- tempfile(fileext = ".js")
  writeLines(c(
    "var store = {}, handlers = {}, clicks = {}, inputs = [], opened = 0;",
    "var sessionStorage = { getItem: k => k in store ? store[k] : null, setItem: (k, v) => { store[k] = v; } };",
    "var A = { id: 'A' }, B = { id: 'B' };",
    "var player = { run: A, T: 300, pause() {}, seek() {} };",
    "var frameEl = { getAttribute: () => 'tok', contentWindow: { Player: player, postMessage() {} } };",
    "var location = { origin: 'o', search: '?x' };",
    "var window = { addEventListener() {}, Shiny: {}, open: () => { opened++; return {}; } };",
    "var document = { getElementById: () => frameEl };",
    "var setInterval = () => 0;",
    "var Shiny = { addCustomMessageHandler: (n, h) => { handlers[n] = h; }, setInputValue: (n, v) => inputs.push(n + ':' + (v.time === undefined ? v.input : v.time)) };",
    "var $ = () => ({ on: function (ev, sel, fn) { if (ev === 'shiny:connected') sel(); else clicks[sel] = fn; } });",
    readLines(js),
    "var all = () => ['#gasShare', '#gasApply', '#gasToStanpumpR'].forEach(k => clicks[k]());",
    "handlers['gas-run']({ token: 'tok', kind: 'load', run: {}, generation: 2 });",
    "all();",
    "var loading = inputs.join(' ') + ' ' + opened;",
    "inputs = []; player.run = B; player.T = 0;",
    "all();",
    "console.log(loading + ' | ' + inputs.join(' ') + ' ' + opened);"), f)
  # while the frame still shows the old case nothing is sent but that it is
  # loading, and no window is opened; once it shows the new case, its time
  expect_equal(system2("node", f, stdout = TRUE),
               "gasLoadingAction:share gasLoadingAction:apply gasLoadingAction:export 0 | gasShareAt:0 gasApplyAt:0 gasExportAt:0 1")
})

# Gemini's GasEngineR audit (round 7), each test failing on 3f42745e
test_that("G5-01: a link opens at the time shown taken up to the dose table's grid, the setting there kept", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "oxygen", 0.1, 1.0006)
  url <- gasEngineShareLink(s, 1.0006, "https://example.org/")
  out <- gasLiveFromLink(queryOf(url))
  expect_equal(out$at, 1.001)
  o <- out$session$DT[out$session$DT$Drug == "oxygen", ]
  expect_true(all(o$Time <= out$at + 1e-9))
  gasLiveStart(out$session, out$at)
  gasLiveSet(out$session, "air", 6.5, out$at)
  o <- out$session$DT[out$session$DT$Drug == "oxygen", ]
  expect_equal(o$Dose[nrow(o)], 0.1)
})

test_that("G5-04: a teaching case that is not one, or named twice, is said", {
  out <- gasLiveFromAddress("?case=does-not-exist")
  expect_null(out$session)
  expect_match(out$notes, "no teaching case")
  id <- gasLiveScenarios()[[1]]$id
  out <- gasLiveFromAddress(paste0("?case=", id, "&case=", id))
  expect_false(is.null(out$session))
  expect_match(out$notes, "Only the first")
})

test_that("G5-04: a link from before Apply reads its panel's settings as an event at time 0", {
  DT <- list(Drug = "ventilation", Time = "0", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)
  out <- gasLiveFromLink(linkOf(DT, inputs = list(weight = 70, weightUnit = 1, physiology_temperature = 32)))
  expect_equal(nrow(out$session$events), 1)
  expect_equal(out$session$events$Time, 0)
  expect_equal(out$session$events$temperature, 32)
})

test_that("G5-05: hostile links are read, refused or said, never stopping the start", {
  DT <- list(Drug = c("ventilation", "oxygen"), Time = c("0", "800"), Dose = c("6.2", "2"),
             Units = c(GAS_VENTILATION_FGC_UNITS, "L/min"))
  out <- gasLiveFromLink(linkOf(DT))
  expect_false(any(out$session$DT$Time > GAS_LIVE_MAX_MINUTES))
  expect_match(out$notes, "after 12 hours", all = FALSE)
  # a %00 in a value is left out, not a stop
  expect_no_error(gasLinkFields("?_inputs_&weight=70&_values_&gasAt=1%002"))
  # an event whose name is null
  DT <- list(Drug = "ventilation", Time = "0", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)
  q <- paste0(linkOf(DT), "&ET=", utils::URLencode('{"Time":[1],"Event":[null],"Settings":[""]}', reserved = TRUE))
  expect_no_error(gasLiveFromLink(q))
  # a link with no format and no Time Display is clock time, as stanpumpR reads it
  enc <- function(x) utils::URLencode(as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), reserved = TRUE)
  q <- paste0("?_inputs_&weight=70&_values_&DT=",
              enc(list(Drug = "ventilation", Time = "08:00", Dose = "6.2", Units = GAS_VENTILATION_FGC_UNITS)))
  expect_match(gasLiveFromLink(q)$notes, "clock time", all = FALSE)
})

# CodeRabbit on PR 1249: the largest patient's starting air passed the
# flowmeter's limit, which a reload then left out
test_that("the largest patient's case keeps its starting air across a reload", {
  s <- gasLiveNew(weight = 250, adjustToFFM = FALSE)
  air <- s$DT$Dose[s$DT$Drug == "air"]
  expect_lte(air, GAS_LIVE_SETTING_MAX[["air"]])
  expect_gt(air, 0)
  out <- gasLiveFromLink(gasLiveCaseQuery(s), local = TRUE)
  a <- out$session$DT[out$session$DT$Drug == "air", ]
  expect_equal(a$Dose[nrow(a)], air)
  expect_false(any(grepl("past the machine's limits", out$notes)))
})
