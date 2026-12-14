# A case moved between GasEngineR and stanpumpR (Steven L. Shafer,
# 2026-12-07: "It would be great if the live session could become a dose
# table and vice versa").
#
# Both directions use stanpumpR's own bookmark, the query string its address
# bar holds after every change (`?_inputs_&weight=70&...&_values_&DT=...`,
# Shiny's URL bookmarking, each value JSON): the dose table (`DT`), the format
# its times are in (`doseTableFormat`), the event table (`ET`) with its
# physiology events, and the patient.
#
# From GasEngineR, gasEngineStanpumpRLink() writes the session up to the time
# shown as such a link, which stanpumpR opens as it opens any link: read as
# untrusted input (R/bookmark-restore.R), its gas rules applied.  From
# stanpumpR, the Export panel's GasEngineR link carries the page's own query
# string to GasEngineR, and gasLiveFromLink() reads it into a new session:
# the patient, the gas rows and the physiology events, every other drug and
# event left out and said.  The link is untrusted there too: the dose table
# goes through restoredDoseTable(), and the physiology settings through
# physiologyEventDecode().

# GasEngineR's address, where config.yml names one: https only, since the
# link carries the case (the patient among it) in its query string, or http
# to this machine for a local run (CodeRabbit on PR 1209); inst/www/app.js
# holds the same rule
gasEngineUrlAccepted <- function(url)
  is.character(url) && length(url) == 1 && !is.na(url) &&
    (grepl("^https://", url) ||
       # the host and an optional port and nothing else before the path, so
       # "http://localhost:x@elsewhere/" is not taken for this machine
       # (CodeRabbit on PR 1209)
       grepl("^http://(localhost|127\\.0\\.0\\.1)(:[0-9]+)?(/|$)", url))

#' The top bar's link to GasEngineR
#'
#' A tab beside the Simulator that opens GasEngineR, fresh, in a tab of its
#' own, at the address \code{config.yml} names; nothing where it names none.
#' @param url config.yml's \code{gas_engine_url}
#' @returns a \code{bslib::nav_item()}, or NULL
#' @keywords internal
gasEngineNavItem <- function(url)
{
  if (!gasEngineUrlAccepted(url)) return(NULL)
  bslib::nav_item(
    # No class "nav-link": Bootstrap's tabs take every .nav-link for a tab,
    # set it tabindex -1 and select it with the arrow keys, which blanked
    # the Simulator (Devin on PR 1230); the Source link's markup
    tags$a(id = "gasEngineNav", href = url, target = "_blank",
           rel = "noopener", title = "The real-time gas simulator, in a new tab",
           icon("lungs"), "GasEngineR")
  )
}

# GasEngineR's patient limits (its own inputs, R/gasEngineApp.R)
GAS_LIVE_PATIENT_LIMITS <- list(weight = c(1, 250), height = c(40, 230), age = c(0, 100))

# The Patient fields a new case did not run as typed, held to
# GAS_LIVE_PATIENT_LIMITS or replaced by a default ("weight 250 kg"): what
# Start again says (Codex's GasEngineR audit, G3-01)
gasLivePatientHeld <- function(input, patient)
{
  fields <- c(weight = "gasWeight", height = "gasHeight", age = "gasAge")
  units <- c(weight = "kg", height = "cm", age = "years")
  held <- character(0)
  for (k in names(fields)) {
    x <- input[[fields[[k]]]]
    if (!(is.numeric(x) && length(x) == 1 && isTRUE(abs(x - patient[[k]]) < 1e-9)))
      held <- c(held, paste(k, patient[[k]], units[[k]]))
  }
  held
}

# The drugs a live session carries
gasLiveDrugs <- function() c("ventilation", GAS_LIVE_FLOWS, GAS_LIVE_AGENTS)

# One value of a query string, as JSON (Shiny writes every bookmarked value
# so); NULL where it is absent or unreadable
gasLinkValue <- function(fields, name)
{
  x <- fields[[name]]
  if (is.null(x)) return(NULL)
  tryCatch(jsonlite::fromJSON(x, simplifyVector = TRUE), error = function(e) NULL)
}

# A query string's `_inputs_` and `_values_` fields, each a named list of the
# raw (URL-decoded) strings
gasLinkFields <- function(query)
{
  if (!is.character(query) || length(query) != 1 || is.na(query)) return(NULL)
  query <- sub("^\\?", "", query)
  parts <- strsplit(query, "&", fixed = TRUE)[[1]]
  section <- NULL
  out <- list(inputs = list(), values = list())
  for (p in parts) {
    if (p == "_inputs_") { section <- "inputs"; next }
    if (p == "_values_") { section <- "values"; next }
    if (is.null(section)) next
    eq <- regexpr("=", p, fixed = TRUE)
    if (eq < 2) next
    # a field that does not decode (a %00 in it) is left out (Gemini's
    # GasEngineR audit, G5-05: it stopped the page's start)
    key <- tryCatch(utils::URLdecode(substr(p, 1, eq - 1)), error = function(e) NULL)
    value <- tryCatch(utils::URLdecode(gsub("+", " ", substr(p, eq + 1, nchar(p)), fixed = TRUE)),
                      error = function(e) NULL)
    if (is.null(key) || is.null(value) || !nzchar(key)) next
    out[[section]][[key]] <- value
  }
  out
}

#' A GasEngineR session as a stanpumpR link
#'
#' The session's dose table up to the time shown, its physiology events and
#' its patient, as the query string of a stanpumpR bookmark.
#'
#' @param s the session (gasLiveNew())
#' @param T minutes, the time shown: what is set after it is left out, and
#'   the plot runs past it
#' @param base stanpumpR's address
#' @returns the address, a string
#' @keywords internal
gasEngineStanpumpRLink <- function(s, T, base = "https://stanpumpr.io/")
{
  T <- as.numeric(T)
  if (!(length(T) == 1 && is.finite(T) && T >= 0)) T <- 0
  DT <- s$DT[s$DT$Time <= T + 1e-9, , drop = FALSE]
  # A flowmeter or vaporizer never opened is not drawn in stanpumpR, where it
  # would be a panel at 0; the ventilator and the carrier gases are kept
  used <- vapply(split(DT$Dose, DT$Drug), function(d) any(d > 0), logical(1))
  keep <- DT$Drug %in% c("ventilation", "air", "oxygen") | DT$Drug %in% names(used)[used]
  DT <- DT[keep, , drop = FALSE]
  DT <- DT[order(DT$Time), , drop = FALSE]
  dose <- as.character(signif(DT$Dose, 6))
  # the drugs and clinical events a link brought that GasEngineR does not
  # run go back as they came, at every time (gasLiveFromLink())
  carried <- if (is.list(s$carried)) s$carried$DT else NULL
  if (is.data.frame(carried) && nrow(carried) > 0) {
    DT <- rbind(DT[, c("Drug", "Time", "Dose", "Units")], carried)
    dose <- c(dose, as.character(carried$Dose))
    o <- order(DT$Time)
    DT <- DT[o, , drop = FALSE]
    dose <- dose[o]
  }
  doses <- list(Drug = DT$Drug, Time = minutesToDisplayTime(DT$Time, "minutes"),
                Dose = dose, Units = DT$Units)

  ev <- s$events
  if (!is.null(ev)) ev <- ev[ev$Time <= T + 1e-9, , drop = FALSE]
  events <- if (is.null(ev) || nrow(ev) == 0)
    list(Time = numeric(0), Event = character(0), Settings = character(0))
  else list(Time = ev$Time, Event = rep("Physiology", nrow(ev)),
            Settings = vapply(seq_len(nrow(ev)), function(i)
              physiologyEventEncode(unlist(ev[i, PHYSIOLOGY_EVENT_FIELDS])), ""))
  clinical <- if (is.list(s$carried)) s$carried$ET else NULL
  if (is.data.frame(clinical) && nrow(clinical) > 0) {
    events <- list(Time = c(events$Time, clinical$Time), Event = c(events$Event, clinical$Event),
                   Settings = c(events$Settings, rep("", nrow(clinical))))
    o <- order(events$Time)
    events <- lapply(events, `[`, o)
  }

  p <- s$patient
  json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA))
  enc <- function(x) utils::URLencode(json(x), reserved = TRUE)
  maximum <- snapMaximum(max(T + 30, 60), "minutes")
  inputs <- c(weight = enc(p$weight), weightUnit = enc(UNIT_KG),
              height = enc(p$height), heightUnit = enc(UNIT_CM),
              age = enc(p$age), ageUnit = enc(UNIT_YEAR), sex = enc(p$sex),
              adjustToFFM = enc(!isFALSE(p$adjustToFFM)),
              timeUnits = enc("minutes"), timeMode = enc("relative"),
              maximum = enc(maximum), minimum = enc(0))
  values <- c(DT = utils::URLencode(as.character(jsonlite::toJSON(doses)), reserved = TRUE),
              doseTableFormat = enc("minutes/relative"),
              ET = utils::URLencode(as.character(jsonlite::toJSON(events, digits = NA)), reserved = TRUE),
              # the I:E ratio applied, as stanpumpR's bookmark keeps it
              ieRatio = enc(checkIERatio(s$ieRatio)))
  paste0(base, "?_inputs_&", paste(names(inputs), inputs, sep = "=", collapse = "&"),
         "&_values_&", paste(names(values), values, sep = "=", collapse = "&"))
}

#' A GasEngineR session as the query its page keeps
#'
#' The whole case, every setting and physiology event whatever the time
#' shown, as a stanpumpR link's query string with the agents drawn and when
#' each was opened (the session's agent timeline, which a rewind reads): the
#' page keeps it in its session storage after every change, so a reload,
#' after a dropped connection too, opens the case where it was
#' (gasLiveFromLink(local = TRUE); Steven L. Shafer, 2026-12-07, step 7).
#'
#' @param s the session (gasLiveNew())
#' @returns the query string, from `?`
#' @keywords internal
gasLiveCaseQuery <- function(s)
{
  q <- sub("^[^?]*", "", gasEngineStanpumpRLink(s, GAS_LIVE_MAX_MINUTES, base = ""))
  agents <- list(Time = as.numeric(s$agents$Time), agent = as.character(s$agents$agent))
  paste0(q, "&gasAgent=", utils::URLencode(as.character(jsonlite::toJSON(s$agent, auto_unbox = TRUE)),
                                           reserved = TRUE),
         "&gasAgents=", utils::URLencode(as.character(jsonlite::toJSON(agents, digits = NA)),
                                         reserved = TRUE))
}

# The agent timeline of a saved case, list(Time, agent) as gasLiveCaseQuery()
# writes it, read as untrusted input: NULL unless the times are finite,
# start at 0, never fall, and every agent is one GasEngineR draws
gasLiveAgentTimeline <- function(x)
{
  if (!is.list(x)) return(NULL)
  time <- suppressWarnings(as.numeric(unlist(x$Time)))
  agent <- unlist(x$agent)
  n <- length(time)
  if (n < 1 || n > GAS_LIVE_MAX_ROWS || !is.character(agent) || length(agent) != n) return(NULL)
  if (any(!is.finite(time)) || abs(time[1]) > 1e-9 || any(diff(time) < 0) ||
      any(time > GAS_LIVE_MAX_MINUTES) || !all(agent %in% GAS_LIVE_DRAWN)) return(NULL)
  data.frame(Time = time, agent = agent, stringsAsFactors = FALSE)
}

#' A GasEngineR session from a stanpumpR link
#'
#' @param query the link's query string (from `?`)
#' @param local TRUE for the case GasEngineR's own tab saved
#'   (gasLiveCaseQuery()): its dose table may hold up to GAS_LIVE_MAX_ROWS rows
#'   and its agent timeline is read; a link from stanpumpR keeps the dose
#'   grid's limit and starts on one agent
#' @returns a list: `session` (gasLiveNew()'s, with the link's patient, gas
#'   rows and physiology events) and `notes`, what was left out, in words;
#'   NULL where the query is not a stanpumpR bookmark with a dose table
#' @keywords internal
gasLiveFromLink <- function(query, local = FALSE)
{
  f <- gasLinkFields(query)
  if (is.null(f) || is.null(f$values$DT)) return(NULL)
  notes <- character(0)
  number <- function(name, unitName, limits, default) {
    x <- suppressWarnings(as.numeric(gasLinkValue(f$inputs, name)))
    u <- suppressWarnings(as.numeric(gasLinkValue(f$inputs, unitName)))
    if (length(u) != 1 || !is.finite(u) || u <= 0) u <- 1
    if (length(x) != 1 || !is.finite(x)) return(default)
    min(max(x * u, limits[1]), limits[2])
  }
  L <- GAS_LIVE_PATIENT_LIMITS
  sex <- gasLinkValue(f$inputs, "sex")
  # A link without the fat-free-mass switch was made before it existed and
  # is read with it off, as stanpumpR reads it (onRestored())
  s <- gasLiveNew(weight = number("weight", "weightUnit", L$weight, 70),
                  age = number("age", "ageUnit", L$age, 40),
                  height = number("height", "heightUnit", L$height, 170),
                  sex = if (identical(sex, SEX_FEMALE)) SEX_FEMALE else SEX_MALE,
                  adjustToFFM = isTRUE(gasLinkValue(f$inputs, "adjustToFFM")))

  # A dose table that cannot be read at all is no case: GasEngineR starts
  # on its own patient inputs; one read in part says so (CodeRabbit on PR
  # 1209)
  raw <- gasLinkValue(f$values, "DT")
  if (is.null(raw)) return(NULL)
  # The I:E ratio applied (stanpumpR's onRestored(): the bookmark's value, or
  # an older link's control), read as untrusted input
  ie <- gasLinkValue(f$values, "ieRatio")
  if (is.null(ie)) ie <- gasLinkValue(f$inputs, "physiology_ie")
  s$ieRatio <- ieRatioFromInput(ie)
  # The tab's own saved case keeps every row the live case held, which
  # setting by setting may pass the dose grid's 499 (Devin's review of PR
  # 1212); a link from stanpumpR keeps the grid's limit
  restored <- restoredDoseTable(raw, getDrugDefaultsGlobal(),
                                limit = if (isTRUE(local)) GAS_LIVE_MAX_ROWS else MAX_DOSE_ROWS - 1L)
  DT <- restored$table
  if (isTRUE(restored$changed))
    notes <- c(notes, "Part of the link's dose table could not be read and was left out.")
  format <- parseTimeFormat(gasLinkValue(f$values, "doseTableFormat"))
  # A link with no format is read as stanpumpR's onRestored() reads it: in
  # its Time Display, and in clock time where it has none (Gemini's
  # GasEngineR audit, G5-05: "08:00" was read as 480 minutes elapsed)
  if (is.null(format)) {
    unit <- gasLinkValue(f$inputs, "timeUnits")
    mode <- gasLinkValue(f$inputs, "timeMode")
    format <- timeFormat(if (is.character(unit) && length(unit) == 1) unit else TIME_UNIT_DEFAULT,
                         if (identical(mode, "relative")) "relative" else "clock")
  }
  if (isClockFormat(format)) {
    notes <- c(notes, paste("The link's dose table is in clock time, which GasEngineR does not read;",
                            "open it in stanpumpR in elapsed time first."))
    DT <- DT[0, , drop = FALSE]
  }
  DT$Time <- displayTimeToMinutes(DT$Time, unit = format[["unit"]])
  DT$Dose <- suppressWarnings(as.numeric(DT$Dose))
  # A row stanpumpR would not simulate (cleanDoseTable()), with no unit
  # among others, is not run here either (CodeRabbit on PR 1209)
  DT <- DT[nzchar(DT$Drug) & nzchar(DT$Units) & is.finite(DT$Time) & is.finite(DT$Dose) &
             DT$Dose >= 0, , drop = FALSE]
  # The drugs GasEngineR does not run are kept aside, whatever their time,
  # and go back with the case to stanpumpR (gasEngineStanpumpRLink()):
  # a case carried across and back lost every intravenous drug without a
  # word (Devin's round-3 soak audit, finding 3; Steven L. Shafer,
  # 2026-12-13, gave it to the Gas Engine Expansion session to decide)
  s$carried <- list(DT = DT[!(DT$Drug %in% gasLiveDrugs()), c("Drug", "Time", "Dose", "Units"), drop = FALSE],
                    ET = NULL)
  rownames(s$carried$DT) <- NULL
  # nothing past the longest case (Gemini's GasEngineR audit, G5-05)
  late <- DT$Time > GAS_LIVE_MAX_MINUTES + 1e-9
  late <- late & DT$Drug %in% gasLiveDrugs()
  if (any(late)) {
    notes <- c(notes, sprintf("Settings after %d hours were left out.", GAS_LIVE_MAX_MINUTES / 60))
    DT <- DT[!late, , drop = FALSE]
  }
  other <- setdiff(unique(DT$Drug), gasLiveDrugs())
  if (length(other) > 0)
    notes <- c(notes, paste0("GasEngineR runs only the gases: ",
                             paste(other, collapse = ", "),
                             if (length(other) == 1) " is" else " are",
                             " kept aside, and go back with the case to stanpumpR."))
  DT <- DT[DT$Drug %in% gasLiveDrugs(), , drop = FALSE]
  # A setting past the machine's own limit is left out, as the machine would
  # not take it (Codex's GasEngineR audit, G7-01: oxygen at 1e9 L/min)
  over <- DT$Dose > unname(GAS_LIVE_SETTING_MAX[DT$Drug]) + 1e-9
  if (any(over)) {
    notes <- c(notes, paste0("Left out, past the machine's limits: ",
                             paste(unique(DT$Drug[over]), collapse = ", "), "."))
    DT <- DT[!over, , drop = FALSE]
  }
  # A link's gas rows replace the session's starting rows: every flowmeter
  # and vaporizer the link does not set at 0 starts at 0, so the machine has
  # it and a case on oxygen alone is not given the starting air (Devin's
  # review of PR 1209; the link's table is stanpumpR's after its own rules);
  # only a link with no ventilator keeps the machine's starting ventilator
  # and air
  if (nrow(DT) > 0) {
    notes <- c(notes, gasLiveTakeTable(s, DT, kept = gasLinkValue(f$values, "gasAgent")))
    # the starting rows the table adds count toward the case's limit, so a
    # case opened is one that takes its next setting (Codex's GasEngineR
    # audit, G5-02: 5,000 rows read became 5,006)
    if (nrow(s$DT) > GAS_LIVE_MAX_ROWS) {
      s$DT <- s$DT[seq_len(GAS_LIVE_MAX_ROWS), , drop = FALSE]
      notes <- c(notes, sprintf("A case holds at most %d settings: the latest were left out.",
                                GAS_LIVE_MAX_ROWS))
    }
    # ... and, in the tab's own saved case, when each agent was opened, which
    # a rewind reads to draw the agent of that time (gasLiveRewind(); Devin's
    # review of PR 1212)
    # GasEngineR's own shared link carries it too (gasEngineShareLink();
    # CodeRabbit on PR 1217); a stanpumpR link has none and starts on one
    # agent
    timeline <- gasLiveAgentTimeline(gasLinkValue(f$values, "gasAgents"))
    # A case with a volatile draws it alone, whatever an older case's
    # timeline says (Devin on PR 1253: a case saved before one volatile per
    # case drew the agent the table had dropped)
    volatile <- gasLiveVolatile(s)
    if (!is.null(volatile)) {
      s$agent <- volatile
      s$agents <- data.frame(Time = 0, agent = volatile, stringsAsFactors = FALSE)
    } else if (!is.null(timeline)) {
      timeline <- timeline[timeline$agent %in% GAS_LIVE_DRAWN, , drop = FALSE]
      if (nrow(timeline) > 0) {
        s$agents <- timeline
        s$agent <- utils::tail(timeline$agent, 1)
      }
    }
  }

  ET <- gasLinkValue(f$values, "ET")
  if (is.list(ET) && !is.null(ET$Event) && length(ET$Event) > 0) {
    time <- suppressWarnings(as.numeric(ET$Time))
    event <- as.character(ET$Event)
    settings <- if (is.null(ET$Settings)) rep("", length(event)) else as.character(ET$Settings)
    # columns of different lengths are not a table: only the rows every
    # column has are read (CodeRabbit on PR 1209)
    n <- min(length(time), length(event), length(settings))
    if (n < max(length(time), length(event), length(settings)))
      notes <- c(notes, "Part of the link's event table could not be read and was left out.")
    # stanpumpR's event table holds MAX_EVENT_ROWS rows, and no more are read
    # (Codex's GasEngineR audit, G7-02: 20,000 took 11 s to decode)
    if (n > MAX_EVENT_ROWS) {
      notes <- c(notes, sprintf("An event table holds at most %d rows: the rest were left out.",
                                MAX_EVENT_ROWS))
      n <- MAX_EVENT_ROWS
    }
    time <- time[seq_len(n)]; event <- event[seq_len(n)]; settings <- settings[seq_len(n)]
    physiology <- event %in% "Physiology"
    ev <- gasLiveEventRows(time[physiology], settings[physiology])
    # one that cannot be read, or at a time before 0, is said (Gemini's
    # GasEngineR audit, G5-05)
    if ((if (is.null(ev)) 0 else nrow(ev)) < length(unique(time[physiology])))
      notes <- c(notes, "Some of the link's physiology events could not be read and were left out.")
    if (!is.null(ev) && nrow(ev) > PHYSIOLOGY_EVENT_MAX) {
      ev <- ev[seq_len(PHYSIOLOGY_EVENT_MAX), , drop = FALSE]
      notes <- c(notes, sprintf("A case holds at most %d physiology events: the latest were left out.",
                                PHYSIOLOGY_EVENT_MAX))
    }
    if (!is.null(ev)) s$events <- ev
    # the clinical events are kept aside too, and go back with the case
    if (any(!physiology)) {
      keep <- !physiology & is.finite(time) & time >= 0 & nzchar(event)
      if (any(keep))
        s$carried$ET <- data.frame(Time = time[keep], Event = event[keep], stringsAsFactors = FALSE)
      notes <- c(notes, "The link's clinical events are kept aside, and go back with the case to stanpumpR.")
    }
  }
  # A link from before Apply (stanpumpR, 2026-12-04) carries its Physiology
  # panel's settings and no physiology event: they are an event at time 0,
  # as stanpumpR reads them (physiologyLinkEvent(); Gemini's GasEngineR
  # audit, G5-04: they were dropped without a word)
  if (is.null(s$events)) {
    parsed <- function(x) lapply(x, function(v) tryCatch(jsonlite::fromJSON(v), error = function(e) NULL))
    old <- tryCatch(physiologyLinkEvent(parsed(f$inputs), parsed(f$values), NULL),
                    error = function(e) NULL)
    if (!is.null(old)) {
      ev <- data.frame(Time = 0)
      for (k in PHYSIOLOGY_EVENT_FIELDS) ev[[k]] <- old[[k]]
      s$events <- ev
    }
  }
  # One altitude for the case, the one in force at its start
  # (gasLiveAdoptAltitude())
  notes <- c(notes, gasLiveAdoptAltitude(s))
  # The time a shared link opens at (gasEngineShareLink()), held to the case
  at <- suppressWarnings(as.numeric(gasLinkValue(f$values, "gasAt")))
  at <- if (length(at) == 1 && is.finite(at) && at > 0) min(at, GAS_LIVE_MAX_MINUTES) else 0
  list(session = s, notes = notes, at = at)
}

# A dose table's gas rows (minutes, numbers) taken into a new session: they
# replace the session's starting rows, every flowmeter and vaporizer the
# table does not set at 0 starting at 0, so the machine has it and a case on
# oxygen alone is not given the starting air (Devin's review of PR 1209); only
# a table with no ventilator keeps the machine's starting ventilator and air.
# `kept`, the agent the case was drawing, where it kept one
# (gasLiveCaseQuery()).  Shared by a link and a teaching case
# (gasLiveFromScenario()).
gasLiveTakeTable <- function(s, DT, kept = NULL)
{
  # One volatile agent for the case (gasLiveVolatile()): a table that gives
  # two keeps the first given, and says so
  note <- NULL
  vol <- DT[DT$Drug %in% GAS_LIVE_AGENTS & DT$Dose > 0, , drop = FALSE]
  if (length(unique(vol$Drug)) > 1) {
    first <- vol$Drug[[which.min(vol$Time)]]
    dropped <- setdiff(unique(vol$Drug), first)
    DT <- DT[!(DT$Drug %in% dropped), , drop = FALSE]
    note <- sprintf("GasEngineR runs a case on one volatile agent: this one runs on %s, and its %s was left out.",
                    first, paste(dropped, collapse = " and "))
  }
  zero <- s$DT
  starter <- !("ventilation" %in% DT$Drug) & zero$Drug %in% c("ventilation", "air")
  zero$Dose[!starter] <- 0
  zero <- zero[!(zero$Drug %in% DT$Drug[DT$Time <= 1e-9]), , drop = FALSE]
  if (any(zero$Drug == "ventilation") && any(DT$Drug == "ventilation")) {
    v <- DT[DT$Drug == "ventilation", , drop = FALSE]
    zero$Units[zero$Drug == "ventilation"] <- v$Units[[which.min(v$Time)]]
  }
  s$DT <- rbind(zero, DT[, c("Drug", "Time", "Dose", "Units")])
  s$DT <- s$DT[order(s$DT$Time), , drop = FALSE]
  rownames(s$DT) <- NULL
  # The oxygen ratio controller holds for a case brought in as for one set
  # on the machine (gasLiveOxygenRatio(); Devin on PR 1253: stanpumpR's own
  # rule gives nitrous oxide 21% oxygen at sea level)
  note <- c(note, gasLiveRatioTable(s))
  # the first volatile agent given (a case of nitrous oxide alone draws the
  # machine's sevoflurane at 0: GAS_LIVE_DRAWN); a case kept by a reload
  # draws what it drew, unless that is no longer its volatile
  given <- DT$Drug[DT$Drug %in% GAS_LIVE_AGENTS & DT$Dose > 0]
  if (is.character(kept) && length(kept) == 1 && kept %in% GAS_LIVE_DRAWN &&
      (!length(given) || identical(kept, given[[1]]))) given <- kept
  if (length(given) > 0) {
    # drawn from the start of the case (gasLiveStart())
    s$agent <- given[[1]]
    s$agents <- data.frame(Time = 0, agent = s$agent, stringsAsFactors = FALSE)
  }
  invisible(note)
}

# The oxygen ratio controller applied to a whole table: wherever the oxygen
# in force is below its share of the nitrous oxide in force, oxygen is raised
# to it at that time, as the machine would (gasLiveOxygenRatio()).  Says so,
# or NULL.
gasLiveRatioTable <- function(s)
{
  oxygenAt <- function(T) {
    o <- s$DT[s$DT$Drug == "oxygen" & s$DT$Time <= T + 1e-9, , drop = FALSE]
    if (nrow(o) == 0) 0 else o$Dose[nrow(o)]
  }
  raised <- numeric(0)
  for (T in sort(unique(s$DT$Time[s$DT$Drug %in% c("oxygen", "nitrousOxide")]))) {
    n <- s$DT[s$DT$Drug == "nitrousOxide" & s$DT$Time <= T + 1e-9, , drop = FALSE]
    if (nrow(n) == 0 || n$Dose[nrow(n)] <= 0) next
    before <- oxygenAt(T)
    gasLiveOxygenRatio(s, "nitrousOxide", n$Dose[nrow(n)], T)
    if (oxygenAt(T) > before + 1e-9) raised <- c(raised, T)
  }
  if (length(raised) == 0) return(NULL)
  s$DT <- s$DT[order(s$DT$Time), , drop = FALSE]
  rownames(s$DT) <- NULL
  sprintf("Oxygen was raised to a quarter of the oxygen and nitrous oxide, as the machine's ratio controller holds it, at %s min.",
          paste(signif(raised, 4), collapse = ", "))
}

# Physiology events from their times and encoded settings
# (physiologyEventEncode()), read as untrusted input: one that cannot be
# decoded is left out, and of two at one time the later is kept.  NULL for
# none.
gasLiveEventRows <- function(time, settings)
{
  rows <- list()
  for (i in which(is.finite(time) & time >= 0)) {
    x <- physiologyEventDecode(settings[[i]])
    if (is.null(x)) next
    row <- data.frame(Time = time[[i]])
    for (k in PHYSIOLOGY_EVENT_FIELDS) row[[k]] <- x[[k]]
    rows[[length(rows) + 1]] <- row
  }
  if (length(rows) == 0) return(NULL)
  ev <- do.call(rbind, rows)
  ev <- ev[!duplicated(ev$Time, fromLast = TRUE), , drop = FALSE]
  ev[order(ev$Time), , drop = FALSE]
}

#' A link to a GasEngineR case, to share
#'
#' The case to the time shown, as GasEngineR reads a stanpumpR link
#' (gasLiveFromLink()), opening at that time (`gasAt`; step 12, Steven L.
#' Shafer, 2026-12-07: a link of GasEngineR's own).  A case's later
#' settings, which the time bar had moved back over, are not in it.
#'
#' @param s the session (gasLiveNew())
#' @param T minutes, the time shown
#' @param base GasEngineR's own address
#' @returns the link
#' @keywords internal
gasEngineShareLink <- function(s, T, base)
{
  T <- suppressWarnings(as.numeric(T))
  if (!(length(T) == 1 && is.finite(T) && T >= 0)) T <- 0
  # the agent drawn at that time (s$agents), which the dose table alone does
  # not say after a vaporizer was changed (Devin's review of PR 1217)
  agent <- if (!is.null(s$agents) && nrow(s$agents) > 0)
    utils::tail(s$agents$agent[s$agents$Time <= T + 1e-9], 1) else s$agent
  if (!length(agent)) agent <- s$agent
  # ... and when each agent was opened up to then, which a rewind in the
  # opened case reads (gasLiveRewind(); CodeRabbit on PR 1217: with the last
  # agent alone, a rewind to before a change of vaporizer drew the later one)
  timeline <- if (!is.null(s$agents) && nrow(s$agents) > 0)
    s$agents[s$agents$Time <= T + 1e-9, , drop = FALSE] else NULL
  agents <- if (!is.null(timeline) && nrow(timeline) > 0)
    paste0("&gasAgents=", utils::URLencode(as.character(jsonlite::toJSON(
      list(Time = as.numeric(timeline$Time), agent = as.character(timeline$agent)), digits = NA)),
      reserved = TRUE)) else ""
  paste0(gasEngineStanpumpRLink(s, T, base = base),
         "&gasAgent=", utils::URLencode(as.character(jsonlite::toJSON(agent, auto_unbox = TRUE)), reserved = TRUE),
         agents,
         "&gasAt=",
         utils::URLencode(as.character(jsonlite::toJSON(gasLiveLinkTime(T), auto_unbox = TRUE, digits = NA)),
                          reserved = TRUE))
}

# The page's own address, without its query, from the session's client data
# (where GasEngineR is served: a shared link must come back to it)
gasEngineOwnAddress <- function(clientData)
{
  protocol <- clientData$url_protocol
  host <- clientData$url_hostname
  port <- clientData$url_port
  path <- clientData$url_pathname
  if (!is.character(protocol) || !is.character(host) || !nzchar(host)) return(NULL)
  paste0(protocol, "//", host,
         if (is.character(port) && nzchar(port) && !port %in% c("80", "443")) paste0(":", port) else "",
         if (is.character(path)) path else "/")
}

#' The case GasEngineR's own address opens
#'
#' A teaching case's link, `?case=<id>` (gasLiveFromScenario()), or a case's
#' (a stanpumpR link, or GasEngineR's own, gasEngineShareLink()); untrusted,
#' as every link is.
#'
#' @param search the address's query string
#' @returns list(session, notes, at, case), or NULL for none
#' @keywords internal
gasLiveFromAddress <- function(search)
{
  if (!is.character(search) || length(search) != 1 || is.na(search)) return(NULL)
  q <- tryCatch(shiny::parseQueryString(search), error = function(e) list())
  named <- names(q) == "case"
  if (any(named)) {
    # a teaching case named that is not one, or named twice, is said
    # (Gemini's GasEngineR audit, G5-04: each opened a new case in silence)
    id <- q[named][[1]]
    teaching <- gasLiveFromScenario(id)
    if (is.null(teaching))
      return(list(session = NULL, notes = sprintf("There is no teaching case \"%s\": a new case was started.",
                                                  substr(paste(id, collapse = ""), 1, 60))))
    notes <- if (sum(named) > 1 || length(id) > 1) "Only the first teaching case named was opened." else character(0)
    return(list(session = teaching$session, notes = notes, at = 0, case = id[[1]]))
  }
  gasLiveFromLink(search)
}
