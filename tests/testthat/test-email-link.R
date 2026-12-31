# The link an Export email carries (R/email-link.R), and the email's greeting.
#
# Until 2026-12-30 the email linked to the session's bookmark as Shiny wrote
# it, and greeted the recipient by the address typed.  A bookmark's address
# is the browser's own report of where the page is, and its inputs are
# whatever the browser sent, so both were the sender's to write: reproduced
# in a browser that day, two messages from the page made the session's link
# read "http://elsewhere.example:7411/Jane Roe MRN 4471/?...", and a name the
# page never had, a sentence where a number goes and the Procedure start's
# text all travelled in the query.  The email's link is now the address this
# deployment is configured at, with the parts of the bookmark the server has
# checked, and the body is not given the recipient's address at all.
#
# Drafted by Claude Code, 2026-12-30, at the request of Steven L. Shafer
# ("Yes to the follow-up").

local_mocked_bindings(outputComments = function(...) {})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG

base <- "https://stanpumpr.io/"
# where the sender's browser says the page is
elsewhere <- "http://elsewhere.example:7411/Jane Roe MRN 4471/"

# A bookmark as Shiny writes one: "_inputs_&name=json&...&_values_&name=json",
# names and JSON percent-encoded.  Written here by hand, so that these tests
# do not hang on Shiny's internals; the last test of the file holds this to
# Shiny's own encoder.
bookmarkJSON <- function(x) {
  as.character(jsonlite::toJSON(x, dataframe = "columns", null = "null", na = "null",
                                auto_unbox = TRUE, digits = I(16), force = TRUE))
}
bookmarkParts <- function(x) {
  if (length(x) == 0) return(character(0))
  paste0(vapply(names(x), utils::URLencode, "", reserved = TRUE, USE.NAMES = FALSE), "=",
         vapply(x, function(v) utils::URLencode(bookmarkJSON(v), reserved = TRUE), "", USE.NAMES = FALSE))
}
bookmark <- function(inputs = list(), values = list(), address = elsewhere) {
  paste0(address, "?", paste(c(if (length(inputs) > 0) c("_inputs_", bookmarkParts(inputs)),
                               if (length(values) > 0) c("_values_", bookmarkParts(values))),
                             collapse = "&"))
}
# the names a link carries, in order
linkNames <- function(link) {
  parts <- strsplit(sub("^[^?]*[?]?", "", link), "&", fixed = TRUE)[[1]]
  parts <- parts[!parts %in% c("_inputs_", "_values_")]
  vapply(parts, function(p) utils::URLdecode(sub("=.*$", "", p)), "", USE.NAMES = FALSE)
}

library <- getDrugDefaultsGlobal()
events <- getEventDefaults()
clinicalEvent <- setdiff(events$Event, PHYSIOLOGY_EVENT_NAME)[[1]]

# An ordinary case: what a session's bookmark holds, every part of it one
# the page's own controls and the server's own tables write
ordinaryInputs <- list(
  age = 50, weight = 70, height = 170, creatinine = NULL, ageUnit = "1",
  sex = "female", pregnant = "FALSE", plasmaLinetype = "blank", cyp2c9 = "*1/*1",
  timeUnits = "minutes", timeMode = "clock", referenceTime = "08:30",
  maximum = 180, minimum = 0, logY = FALSE, adjustToFFM = TRUE,
  addedPlots = c("MEAC", "Events")
)
editedLibrary <- library
editedLibrary$Color[editedLibrary$Drug == "propofol"] <- "#112233"
ordinaryValues <- list(
  DT = data.frame(Drug = c("propofol", "fentanyl", ""), Time = c("08:30", "5", ""),
                  Dose = c("2", "100", ""), Units = c("mg/kg", "mcg", ""),
                  stringsAsFactors = FALSE),
  doseTableFormat = "minutes/clock",
  ET = data.frame(Time = c(10, 30), Event = c(clinicalEvent, PHYSIOLOGY_EVENT_NAME),
                  Settings = c("", physiologyEventEncode(c(cardiac = 0.5))),
                  stringsAsFactors = FALSE),
  macThreshold = 0.1,
  shuntRule = SHUNT_BOOKMARK_RULE,
  ieRatio = 2,
  endCe = list(propofol = 1.2),
  drugLibrary = changedDrugLibrary(editedLibrary),
  bayes = data.frame(Drug = "propofol", Time = 20, Concentration = 3, stringsAsFactors = FALSE)
)
emailed <- function(inputs = ordinaryInputs, values = ordinaryValues, address = elsewhere) {
  emailLink(bookmark(inputs, values, address), base, pageControls(), library, events)
}

test_that("an ordinary case loses nothing, and opens at this deployment's address", {
  expect_false(is.null(ordinaryValues$drugLibrary))
  # every part as written, in the bookmark's own order
  expect_identical(emailed(), bookmark(ordinaryInputs, ordinaryValues, address = base))
  # and never at the address the browser reported, whatever that was
  expect_true(startsWith(emailed(), paste0(base, "?_inputs_&")))
  expect_no_match(utils::URLdecode(emailed()), "elsewhere|Jane Roe|4471|7411")
  expect_identical(emailed(address = "javascript:alert(1)//"),
                   bookmark(ordinaryInputs, ordinaryValues, address = base))
})

test_that("an input travels only where the page has that control and it can hold the value", {
  ordinary <- emailed()
  hostile <- list(
    # no control of that name
    list(anything = "John Doe DOB 1950-01-01"),
    list(emailComments = "John Doe MRN 12345"),
    # a text box: the address typed, the Help search, the time beside Apply
    list(recipient = "john.doe.mrn12345@example.com"),
    list(help_search = "John Doe"),
    list(physiologyTime = "John Doe"),
    # a sentence where a number goes, and more than one number
    list(creatinine = "Mary Major, room 12"),
    list(age = "fifty"),
    list(age = c(50, 51)),
    list(maximum = "one hour"),
    list(maximum = c(0, 60, 120)),
    # not one of the control's own choices
    list(sex = "John Doe"),
    list(sex = c("male", "female")),
    list(cyp2c9 = list(a = "John Doe")),
    list(timeUnits = "fortnights"),
    # not a tick
    list(logY = "yes please"),
    list(logY = c(TRUE, FALSE)),
    # a box the group does not have
    list(addedPlots = c("MEAC", "John Doe")),
    # the Procedure start: a time of day or nothing
    list(referenceTime = "Jane Roe MRN 4471"),
    list(referenceTime = "08:30 John"),
    list(referenceTime = c("08:30", "09:30"))
  )
  for (case in hostile) {
    label <- paste(names(case), bookmarkJSON(case[[1]]))
    inputs <- c(ordinaryInputs[setdiff(names(ordinaryInputs), names(case))], case)
    kept <- emailed(inputs)
    expect_false(names(case) %in% linkNames(kept), label = label)
    # and the rest of the case is all there
    expect_setequal(linkNames(kept), setdiff(linkNames(ordinary), names(case)))
    expect_no_match(utils::URLdecode(kept), "John|Jane|Mary|fortnights|fifty|one hour", label = label)
  }
  # what each kind does hold
  for (case in list(list(creatinine = 1.1), list(creatinine = NULL), list(maximum = c(0, 60)),
                    list(addedPlots = NULL), list(addedPlots = "Interaction"),
                    list(referenceTime = "8:05 pm"), list(pregnant = "TRUE"),
                    list(ageUnit = "0.08333333"))) {
    inputs <- c(ordinaryInputs[setdiff(names(ordinaryInputs), names(case))], case)
    expect_true(names(case) %in% linkNames(emailed(inputs)),
                label = paste(names(case), bookmarkJSON(case[[1]])))
  }
})

test_that("a saved value travels only where a link's reader accepts it whole", {
  ordinary <- emailed()
  replaced <- function(name, value) {
    values <- ordinaryValues
    values[name] <- list(value)
    emailed(values = values)
  }
  measured <- function(drug) data.frame(Drug = drug, Time = 20, Concentration = 3, stringsAsFactors = FALSE)
  hostile <- list(
    # a measured level's drug is a grid's cell, which is whatever the page sent
    bayes = measured("John Doe MRN 12345"),
    bayes = measured(c("propofol", "John Doe")),
    bayes = "John Doe",
    ET = data.frame(Time = 10, Event = "John Doe", Settings = "", stringsAsFactors = FALSE),
    ET = data.frame(Time = 10, Event = PHYSIOLOGY_EVENT_NAME, Settings = "John Doe", stringsAsFactors = FALSE),
    endCe = list("John Doe" = 1.2),
    endCe = list(propofol = "John Doe"),
    drugLibrary = data.frame(Drug = "John Doe", Color = "#112233", stringsAsFactors = FALSE),
    drugLibrary = data.frame(Drug = "propofol", Color = "John Doe", stringsAsFactors = FALSE),
    drugLibrary = data.frame(Drug = "propofol", Note = "John Doe", stringsAsFactors = FALSE),
    doseTableFormat = "John/Doe",
    macThreshold = "John Doe",
    ieRatio = c(1, 2),
    shuntRule = "John Doe"
  )
  for (i in seq_along(hostile)) {
    name <- names(hostile)[[i]]
    label <- paste(name, bookmarkJSON(hostile[[i]]))
    kept <- replaced(name, hostile[[i]])
    expect_false(name %in% linkNames(kept), label = label)
    expect_setequal(linkNames(kept), setdiff(linkNames(ordinary), name))
    expect_no_match(utils::URLdecode(kept), "John", label = label)
  }
  # a value the server never writes
  values <- c(ordinaryValues, list(note = "John Doe MRN 12345"))
  expect_identical(emailed(values = values), ordinary)
})

test_that("a dose table the reader would not accept whole leaves no case in the link", {
  # Without its dose table a link reopens no case (isBookmarkRestore()), so
  # the email carries the plain address rather than a patient with no doses
  table <- function(drug = "propofol", time = "0", dose = "2", units = "mg/kg") {
    data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
  }
  for (doses in list(table(drug = "John Doe MRN 12345"),
                     table(time = "John Doe"),
                     table(dose = "Jane Roe"),
                     table(units = "John Doe"),
                     # a unit the library has, which this drug does not offer
                     table(units = "L/min"),
                     # text beside no drug
                     table(drug = "", time = "John Doe"),
                     "John Doe")) {
    values <- ordinaryValues
    values$DT <- doses
    expect_identical(emailed(values = values), base, label = bookmarkJSON(doses))
  }
  # nor one cut off the link altogether
  expect_identical(emailed(values = ordinaryValues[names(ordinaryValues) != "DT"]), base)
  # the units the session's own library offers are the session's
  values <- ordinaryValues
  values$DT <- table(units = "L/min")
  offered <- library
  offered$Units[offered$Drug == "propofol"] <- list(c(unlist(offered$Units[offered$Drug == "propofol"]), "L/min"))
  expect_true("DT" %in% linkNames(emailLink(bookmark(ordinaryInputs, values), base, pageControls(), offered, events)))
})

test_that("a link that cannot be read is answered with less of a link, never with the bookmark", {
  controls <- pageControls()
  link <- function(url) emailLink(url, base, controls, library, events)
  # no query, no bookmark, not a string
  for (url in list("", elsewhere, NULL, NA_character_, 12, list("a"), c("a", "b"))) {
    expect_identical(link(url), base)
  }
  doses <- bookmarkParts(ordinaryValues["DT"])
  whole <- paste0(base, "?_values_&", doses)
  expect_identical(link(paste0(elsewhere, "?_values_&", doses)), whole)
  # before either heading; a part with no value; a value that is not JSON,
  # among them a bare address, which is read as text and never fetched;
  # an encoding that is not one
  for (extra in c("age=50&_values_", "_inputs_&John%20Doe&_values_", "_inputs_&age=5e&_values_",
                  "_inputs_&sex=https%3A%2F%2Felsewhere.example%2Fx.json&_values_",
                  "_inputs_&age=%zz&_values_", "_inputs_&=50&_values_", "_inputs_&&&_values_")) {
    expect_identical(link(paste0(elsewhere, "?", extra, "&", doses)), whole, label = extra)
  }
  # no address configured: no link at all
  expect_identical(emailLink(bookmark(ordinaryInputs, ordinaryValues), "", controls, library, events), "")
  # and where reading fails outright the plain address
  local_mocked_bindings(emailLinkQuery = function(...) stop("unreadable"))
  expect_identical(link(bookmark(ordinaryInputs, ordinaryValues)), base)
})

test_that("every teaching scenario's tables are ones the email's link keeps", {
  # The check is the reader's own, so it has to pass what the program itself
  # writes: a link that lost an ordinary case's doses would reopen nothing
  scenarios <- helpScenarios()
  expect_true(length(scenarios) > 50)
  lost <- character(0)
  for (s in scenarios) {
    values <- list(DT = helpScenarioDoseTable(s), ET = helpScenarioEventTable(s))
    kept <- linkNames(emailLink(bookmark(values = values), base, pageControls(), library, events))
    if (!setequal(kept, c("DT", "ET"))) lost <- c(lost, s$id)
  }
  expect_identical(lost, character(0))
})

test_that("the page's controls are read off the page as written", {
  ui <- shiny::fluidPage(
    shiny::numericInput("n", "N", 1),
    shiny::sliderInput("s", "S", 0, 10, 5),
    shiny::checkboxInput("c", "C"),
    shiny::selectInput("sel", "Sel", c(A = "a&b", B = "b<c", C = "*1/*1")),
    shiny::radioButtons("r", "R", c("x", "y")),
    shiny::checkboxGroupInput("g", "G", c("p", "q")),
    # written by a function that runs only when the page is rendered
    shinyWidgets::radioGroupButtons("w", "W", c("u", "v")),
    shiny::textInput("t", "T"),
    shiny::textAreaInput("ta", "TA"),
    shiny::passwordInput("pw", "PW")
  )
  controls <- pageControlsOf(ui)
  expect_identical(controls$number, "n")
  expect_identical(controls$slider, "s")
  expect_identical(controls$checkbox, "c")
  expect_identical(controls$choice$sel, c("a&b", "b<c", "*1/*1"))
  expect_identical(controls$choice$r, c("x", "y"))
  expect_identical(controls$choice$w, c("u", "v"))
  expect_identical(controls$multiple, list(g = c("p", "q")))
  # a box that takes typed text is no control a link may set
  expect_false(any(c("t", "ta", "pw") %in% c(unlist(controls[c("number", "slider", "checkbox")]),
                                             names(controls$choice), names(controls$multiple))))
})

test_that("the page's own controls: every kind is found, and no text box is among them", {
  controls <- pageControls()
  expect_true(all(c("age", "weight", "height", "creatinine") %in% controls$number))
  expect_true(all(c("maximum", "minimum", "yaxisHeight") %in% controls$slider))
  expect_true(all(c("logY", "adjustToFFM", "showThreshold") %in% controls$checkbox))
  expect_setequal(controls$choice$sex, SEX_VALUES)
  expect_setequal(controls$choice$timeMode, TIME_MODES)
  expect_setequal(controls$choice$timeUnits, names(TIME_UNITS))
  expect_setequal(controls$choice$cyp2c9, CYP2C9_VALUES)
  expect_true(all(c("pregnant", "plasmaLinetype", "effectsiteLinetype", "ageUnit") %in% names(controls$choice)))
  expect_identical(controls$multiple$addedPlots, bookmarkMultipleInputs()$addedPlots)
  all <- c(controls$number, controls$slider, controls$checkbox, names(controls$choice), names(controls$multiple))
  expect_false(any(c("referenceTime", "recipient", "help_search", "physiologyTime") %in% all))
  # built outside any session and kept for the process
  expect_identical(pageControls(), controls)
})

test_that("the address is this deployment's setting, held to a plain web address", {
  expect_identical(DEFAULT_CONFIG$public_url, base)
  expect_identical(emailLinkBase(DEFAULT_CONFIG), base)
  expect_identical(emailLinkBase(list(public_url = "https://example.org")), "https://example.org")
  expect_identical(emailLinkBase(list(public_url = "https://example.org:8443/a/b-c_d/")),
                   "https://example.org:8443/a/b-c_d/")
  # The case travels in the link, so it opens over https.  Plain http is for
  # the machine itself, a copy run on one's own computer (Devin's review of
  # PR 1496: a remote http address was taken)
  for (local in c("http://localhost:3838/stanpumpr/", "http://localhost", "http://127.0.0.1:7411/")) {
    expect_identical(emailLinkBase(list(public_url = local)), local)
  }
  for (remote in c("http://example.org/", "http://stanpumpr.io/", "http://localhost.example.org/",
                   "http://127.0.0.1.example.org/", "http://localhostx/", "http://10.0.0.5:3838/")) {
    expect_identical(emailLinkBase(list(public_url = remote)), "", label = remote)
  }
  for (bad in list(NULL, "", NA_character_, 12, c("https://a.example/", "https://b.example/"),
                   "javascript:alert(1)", "ftp://example.org/", "https://example.org/Jane Roe/",
                   "https://example.org/?a=b", "https://example.org/#x", "https://user@example.org/",
                   "https://example.org/<b>", paste0("https://example.org/", strrep("a", EMAIL_LINK_BASE_MAX)))) {
    expect_identical(emailLinkBase(list(public_url = bad)), "", label = paste(format(bad), collapse = " "))
  }
  # a setting, so it can come from the environment like the others
  expect_identical(CONFIG_ENV_SETTINGS$public_url, "character")
})

test_that("no link can be asked for from the environment as well as from config.yml", {
  # The word for it is "none".  The empty string alone could not be said from
  # the environment, where an empty variable reads as unset: on a host with
  # no config.yml, STANPUMPR_PUBLIC_URL="" fell through to the default and
  # the email linked to the public app all the same (Devin's review of PR
  # 1496, reproduced).
  expect_identical(EMAIL_LINK_NONE, "none")
  variable <- configEnvName("public_url")
  expect_identical(variable, "STANPUMPR_PUBLIC_URL")
  base <- function(config = list()) emailLinkBase(configWithEnvironment(config))
  withr::with_envvar(stats::setNames(NA_character_, variable),
                     expect_identical(base(), DEFAULT_CONFIG$public_url))
  withr::with_envvar(stats::setNames("none", variable), expect_identical(base(), ""))
  withr::with_envvar(stats::setNames(" None ", variable), expect_identical(base(), ""))
  withr::with_envvar(stats::setNames("https://my.example/app/", variable),
                     expect_identical(base(), "https://my.example/app/"))
  # an empty variable is an unset one, as for every setting: the default
  withr::with_envvar(stats::setNames("", variable),
                     expect_identical(base(), DEFAULT_CONFIG$public_url))
  # config.yml is kept as written, and wins: "" and "none" both mean no link
  withr::with_envvar(stats::setNames("https://my.example/app/", variable), {
    expect_identical(base(list(public_url = "")), "")
    expect_identical(base(list(public_url = "none")), "")
  })
  # and with none, the email says nothing of reloading
  expect_identical(emailLink("https://stanpumpr.io/?_values_&DT=1", base = ""), "")
})

test_that("the body greets nobody by the address, and says nothing of a link it does not have", {
  # no argument takes the address, as none takes a comment
  expect_identical(names(formals(generateBodyText)), c("values", "ageUnit", "weightUnit", "heightUnit", "url"))
  expect_false("recipient" %in% names(formals(generateEmail)))
  expect_false("recipient" %in% all.names(body(generateBodyText)))
  expect_false("recipient" %in% all.names(body(generateEmail)))
  values <- list(age = 50, ageUnit = 1, weight = 70, weightUnit = 1, height = 170, heightUnit = 1,
                 sex = "male", timeUnit = "minutes", maximum = 60,
                 recipient = "john.doe.mrn12345@example.com")
  body <- generateBodyText(values, "years", "kilograms", "cms", paste0(base, "?_values_&DT=1"))
  expect_match(body, "<p>Hello,<p>", fixed = TRUE)
  expect_no_match(body, "Dear |john[.]doe|mrn12345|example[.]com")
  expect_match(body, paste0("reload the file from <a href=\"", base, "?_values_&amp;DT=1\">stanpumpR</a>"), fixed = TRUE)
  none <- generateBodyText(values, "years", "kilograms", "cms", "")
  expect_no_match(none, "reload the file|carried in a link|href=\"\"")
  expect_match(none, "50 years-old male weighing 70 kilograms and 170 cms tall", fixed = TRUE)
  expect_match(none, "Thank you for using stanpumpR", fixed = TRUE)
})

test_that("the body promises a reload only beside a link that carries the case", {
  # emailLink() answers the plain address where it cannot send the case, and
  # that address opens the program with nothing in it.  "You should be able to
  # reload the file" beside it was a false statement over the author's name
  # (CodeRabbit on PR 1496: a user who relies on the email to reopen every
  # case can lose work).
  values <- list(age = 50, ageUnit = 1, weight = 70, weightUnit = 1, height = 170, heightUnit = 1,
                 sex = "male", timeUnit = "minutes", maximum = 60)
  expect_true(emailLinkHasCase(paste0(base, "?_values_&DT=1")))
  expect_false(emailLinkHasCase(base))
  expect_false(emailLinkHasCase(""))
  expect_false(emailLinkHasCase(NULL))
  plain <- generateBodyText(values, "years", "kilograms", "cms", base)
  expect_no_match(plain, "reload the file", fixed = TRUE)
  expect_match(plain, paste0("This simulation could not be carried in a link, so the link to <a href=\"",
                             base, "\">stanpumpR</a> opens the program without it."), fixed = TRUE)
  expect_match(plain, "The attached spreadsheet records what was entered.", fixed = TRUE)
  # and the two sentences are never both there
  whole <- generateBodyText(values, "years", "kilograms", "cms", paste0(base, "?_values_&DT=1"))
  expect_match(whole, "reload the file", fixed = TRUE)
  expect_no_match(whole, "could not be carried", fixed = TRUE)
  # what emailLink() answers for a case it cannot send is such a plain address
  forged <- emailLink(bookmark(values = list(DT = "not a table")), base, pageControls(), library, events)
  expect_identical(forged, base)
  expect_match(generateBodyText(values, "years", "kilograms", "cms", forged), "could not be carried", fixed = TRUE)
})

test_that("a link longer than the server opens is not sent", {
  # The server answers a request line past MAX_BOOKMARK_URL_CHARS with 414, so
  # such a link reopens nothing.  The session's bookmark is held to that
  # length at its own address, and this deployment's may be longer: a case of
  # 7,872 characters there was 8,031 at a configured address of 181
  # (CodeRabbit on PR 1496, reproduced first).
  doses <- function(n) data.frame(Drug = rep("propofol", n), Time = as.character(seq_len(n)),
                                  Dose = rep("2", n), Units = rep("mg/kg", n), stringsAsFactors = FALSE)
  session <- function(n) bookmark(values = list(DT = doses(n)), address = "http://127.0.0.1/")
  query <- function(n) sub("^[^?]*[?]", "", session(n))
  # the largest case the default address can carry
  room <- MAX_BOOKMARK_URL_CHARS - nchar(base) - 1L
  fits <- vapply(1:300, function(n) nchar(query(n)) <= room, TRUE)
  expect_true(any(fits) && !all(fits))
  n <- max(which(fits))
  # one the address bar keeps, so the session's own link is a working one
  expect_null(bookmarkForAddressBar(session(n))$problem)
  kept <- emailLink(session(n), base, pageControls(), library, events)
  expect_identical(kept, paste0(base, "?", query(n)))
  expect_true(emailLinkHasCase(kept))
  # a longer address this deployment could be configured with
  longer <- function(extra) paste0("https://", strrep("a", extra), "stanpumpr.io/")
  spare <- MAX_BOOKMARK_URL_CHARS - nchar(kept)
  expect_identical(emailLinkBase(list(public_url = longer(spare + 1L))), longer(spare + 1L))
  # exactly the limit is sent
  atLimit <- emailLink(session(n), longer(spare), pageControls(), library, events)
  expect_identical(nchar(atLimit), MAX_BOOKMARK_URL_CHARS)
  expect_identical(atLimit, paste0(longer(spare), "?", query(n)))
  # one character more is not: the plain address, never a link that fails
  over <- emailLink(session(n), longer(spare + 1L), pageControls(), library, events)
  expect_identical(over, longer(spare + 1L))
  expect_false(emailLinkHasCase(over))
  # and so for the next case up at the default address
  expect_identical(emailLink(session(n + 1L), base, pageControls(), library, events), base)
  # a session link that was already too long is no different
  expect_false(is.null(bookmarkForAddressBar(session(300))$problem))
  expect_identical(emailLink(session(300), base, pageControls(), library, events), base)
})

test_that("Send hands the email this link, whatever the session's own link says", {
  .sprglobals$config <- modifyList(DEFAULT_CONFIG, list(email_username = "u@example.org", email_password = "p"))
  on.exit(.sprglobals$config <- DEFAULT_CONFIG, add = TRUE)
  calls <- list()
  local_mocked_bindings(sendSlide = function(...) {
    calls[[length(calls) + 1]] <<- list(...)
    TRUE
  })
  local_mocked_bindings(shinyalert = function(...) NULL, .package = "shinyalert")
  local_mocked_bindings(showPageSpinner = function(...) NULL, hidePageSpinner = function(...) NULL,
                        .package = "shinycssloaders")
  forged <- bookmark(
    c(ordinaryInputs, list(anything = "John Doe DOB 1950-01-01", creatinine = "Mary Major, room 12")),
    c(ordinaryValues, list(note = "John Doe")))
  shiny::testServer(app_server, {
    do.call(session$setInputs, list(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
      plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
      weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
      sex = "female", pregnant = FALSE, showThreshold = FALSE, normalization = "none",
      typical = "Range", logY = FALSE))
    dt <- doseTableInit[1, ]
    dt[1, ] <- list("propofol", "0", "2", "mg/kg")
    dt[2, ] <- list("", "", "", "")
    session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    # the session's link as a page can make it read
    url(forged)
    session$setInputs(recipient = "user@example.com")
    session$setInputs(sendSlide = 1)
    expect_length(calls, 1)
    sent <- calls[[1]]$values$url
    expect_true(startsWith(sent, paste0(DEFAULT_CONFIG$public_url, "?_inputs_&")))
    expect_no_match(utils::URLdecode(sent), "elsewhere|Jane Roe|John Doe|Mary Major|anything|note=")
    expect_true(all(c("age", "sex", "DT", "ET") %in% linkNames(sent)))
    # what the downloads read is untouched: the session's own link
    expect_identical(exportValues()$url, forged)
    expect_false(session$isClosed())
  })
})

test_that("the bookmark these tests write is the one Shiny writes", {
  ns <- asNamespace("shiny")
  skip_if_not(exists("ShinySaveState", ns) && exists("encodeShinySaveState", ns),
              "Shiny's bookmark encoder is not where it was")
  # endCe as the server holds it, a named vector, which Shiny writes as the
  # object this file's list becomes
  values <- ordinaryValues
  values$endCe <- c(propofol = 1.2)
  state <- ns$ShinySaveState$new(
    input = do.call(shiny::reactiveValues, ordinaryInputs), exclude = character(0),
    onSave = function(state) for (name in names(values)) state$values[[name]] <- values[[name]])
  shinys <- suppressMessages(shiny::isolate(ns$encodeShinySaveState(state)))
  read <- function(query) {
    parts <- strsplit(query, "&", fixed = TRUE)[[1]]
    sort(vapply(parts, utils::URLdecode, "", USE.NAMES = FALSE))
  }
  expect_identical(read(shinys), read(sub("^[^?]*[?]", "", bookmark(ordinaryInputs, ordinaryValues))))
  # and the email keeps all of Shiny's own, as written
  expect_identical(emailLink(paste0(elsewhere, "?", shinys), base, pageControls(), library, events),
                   paste0(base, "?", shinys))
})

.sprglobals$config <- oldConfig
