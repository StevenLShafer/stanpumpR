# The app hardening that followed the external security audit of 2026-11-02
# (every claim re-checked; the bookmark findings in a headless browser).

dd <- getDrugDefaultsGlobal()

test_that("a link's dose table is rebuilt from what the grid would accept", {
  link <- list(
    Drug  = c("propofol", "<img src=x onerror=alert(1)>", "fentanyl", "fentanyl", "", "propofol"),
    Time  = c("0", "<b>t</b>", "5", "<img>", "", strrep("9", 5000)),
    Dose  = c("2", "", "50", "1", "", "1"),
    Units = c("mg/kg", "<img>", "furlongs", "mcg", "", "mg/kg"))
  r <- restoredDoseTable(link, dd)
  expect_true(r$changed)
  expect_identical(names(r$table), c("Drug", "Time", "Dose", "Units"))
  expect_true(all(vapply(r$table, is.character, TRUE)))
  # the good row as it was
  expect_identical(unlist(r$table[1, ]), c(Drug = "propofol", Time = "0", Dose = "2", Units = "mg/kg"))
  # an unknown drug empties its row
  expect_identical(unlist(r$table[2, ], use.names = FALSE), rep("", 4))
  # a unit the drug does not offer is blanked, never swapped for its default
  expect_identical(r$table$Units[3], "")
  # an unreadable time is blanked; the rest of the row stays
  expect_identical(unlist(r$table[4, ], use.names = FALSE), c("fentanyl", "", "1", "mcg"))
  expect_identical(r$table$Time[6], "")
  # nothing HTML-shaped survives anywhere
  expect_false(any(grepl("<", unlist(r$table))))
  # and the table the grid draws validates
  expect_true(validateDoseTableInput(r$table, dd))
})

test_that("an ordinary bookmark's dose table is restored unchanged", {
  link <- list(Drug = c("propofol", "fentanyl", "", ""), Time = c("0", "10", "", ""),
               Dose = c("2", "50", "", ""), Units = c("mg/kg", "mcg", "", ""))
  r <- restoredDoseTable(link, dd)
  expect_false(r$changed)
  expect_identical(r$table, as.data.frame(link, stringsAsFactors = FALSE))
  # Shiny parses a numeric dose column as numbers
  r <- restoredDoseTable(list(Drug = "propofol", Time = "0", Dose = 2, Units = "mg/kg"), dd)
  expect_false(r$changed)
  expect_identical(r$table$Dose, "2")
})

test_that("every teaching scenario's dose table survives the restore unchanged", {
  n <- 0
  for (sc in helpScenarios()) {
    dt <- helpScenarioDoseTable(sc)
    if (is.null(dt) || nrow(dt) == 0) next
    # what the bookmark carries: the table's columns, as Shiny parses them
    r <- restoredDoseTable(jsonlite::fromJSON(jsonlite::toJSON(as.list(dt))), dd)
    expect_false(r$changed, info = sc$id)
    n <- n + 1
  }
  expect_gt(n, 50)
})

test_that("a link whose tables are not tables neither crashes nor restores", {
  # DT = "abc" ended the session at startup
  expect_false(isBookmarkRestore(list(DT = "abc")))
  expect_true(opensOnStartupMenu(list(DT = "abc")))
  expect_true(isBookmarkRestore(list(DT = list(Drug = "propofol"))))
  for (x in list("abc", 1, list(Foo = 1), list(Drug = list(list(1, 2)), Time = "0", Dose = "1", Units = "mg"))) {
    r <- restoredDoseTable(x, dd)
    expect_true(r$changed)
    expect_true(validateDoseTableInput(r$table, dd))
  }
  # too many rows: capped at what the grid holds
  n <- MAX_DOSE_ROWS + 50
  r <- restoredDoseTable(list(Drug = rep("propofol", n), Time = rep("0", n),
                              Dose = rep("1", n), Units = rep("mg", n)), dd)
  expect_true(r$changed)
  expect_equal(nrow(r$table), MAX_DOSE_ROWS - 1L)
})

test_that("a link's event table keeps only known events at readable times", {
  ev <- getEventDefaults()
  known <- ev$Event[1]
  r <- restoredEventTable(list(Time = c(5, 10, -1, NA), Event = c(known, "<img>", known, known)),
                          ev, eventTableInit)
  expect_true(r$changed)
  # (Settings: a Physiology row's, "" for every other event; R/physiologyEvents.R)
  expect_identical(r$table, data.frame(Time = 5, Event = known, Settings = "",
                                       stringsAsFactors = FALSE))
  expect_true(validateEventTableInput(r$table, ev))
  # no Event column stopped the restore part way
  expect_identical(restoredEventTable(list(Foo = 1), ev, eventTableInit)$table, eventTableInit)
  # an empty one is no change
  r <- restoredEventTable(list(Time = list(), Event = list()), ev, eventTableInit)
  expect_false(r$changed)
  expect_identical(r$table, eventTableInit)
})

test_that("a table goes to the server's log as its size only", {
  out <- capture.output(withr::with_options(list(ECHO_OUTPUT_COMMENTS = TRUE),
    outputComments(data.frame(Drug = "propofol", Dose = 2))))
  expect_match(paste(out, collapse = "\n"), "<table: 1 rows x 2 columns>")
  expect_false(any(grepl("propofol", out)))
  # nor does the email recipient
  src <- deparse(sendSlide)
  expect_false(any(grepl("outputComments\\([^)]*recipient", src)))
})

test_that("the email has no free-text field: no comment box, and nothing reads one", {
  # Until 2026-12-30 the Export panel had a comment box, sent in the body of
  # the email behind a ticked "no PHI" box.  The hostile case is not a typing
  # mistake but somebody who means it: a patient's identity typed, the box
  # ticked, and stanpumpR's own email forwarded to the patient (Richard
  # Epstein's point; removed on Steven L. Shafer's decision of that day).
  # The form: an address and a button, with mail configured
  old <- .sprglobals$config
  on.exit(.sprglobals$config <- old, add = TRUE)
  .sprglobals$config <- modifyList(DEFAULT_CONFIG, list(email_username = "u@example.org", email_password = "p"))
  html <- as.character(htmltools::renderTags(app_ui()(list()))$html)
  expect_match(html, "id=\"recipient\"", fixed = TRUE)
  expect_no_match(html, "<textarea", fixed = TRUE)
  expect_no_match(html, "emailComments|commentSafe")
  # The server: no code reads either input, so one a page forges goes nowhere
  # (the names of the calls, so a comment that mentions them does not count)
  expect_false(any(c("emailComments", "commentSafe") %in% all.names(body(app_server))))
  # The body: no argument to carry one, and no heading to put it under
  # (nor, since the follow-up of the same day, the recipient's address:
  # test-email-link.R)
  expect_setequal(names(formals(generateBodyText)),
                  c("values", "ageUnit", "weightUnit", "heightUnit", "url"))
  expect_false(any(c("comments", "comment") %in% all.names(body(generateBodyText))))
  expect_false(any(c("comments", "comment") %in% all.names(body(generateEmail))))
})

test_that("what a page sends under the retired comment's names does not travel in a link", {
  # The email links to the session's bookmark, and a bookmark carries every
  # input the browser sent, whether or not the page has a control for it.  So
  # removing the comment box is not enough: with its two names also dropped
  # from bookmarksToExclude, a comment a page forged under the old name was
  # written into the link the email carries, where before the removal it was
  # not (Devin's review of PR 1491, reproduced in a browser on a6edfd5).
  retired <- c("emailComments", "commentSafe")
  expect_true(all(retired %in% bookmarksToExclude))

  # What Shiny writes for such a session, by the encoder doBookmark() itself
  # uses, under the app's own exclusions
  ns <- asNamespace("shiny")
  skip_if_not(exists("ShinySaveState", ns) && exists("encodeShinySaveState", ns),
              "Shiny's bookmark encoder is not where it was")
  link <- function(exclude) {
    input <- shiny::reactiveValues(age = 50, emailComments = "John Doe MRN 12345", commentSafe = TRUE)
    state <- ns$ShinySaveState$new(input = input, exclude = exclude)
    utils::URLdecode(shiny::isolate(ns$encodeShinySaveState(state)))
  }
  kept <- link(bookmarksToExclude)
  expect_match(kept, "age=50", fixed = TRUE)
  expect_no_match(kept, "John Doe|emailComments|commentSafe")
  # and it is the list that keeps them out: without the two names, they travel
  expect_match(link(setdiff(bookmarksToExclude, retired)), "John Doe MRN 12345", fixed = TRUE)
})

test_that("the email's link is the server's own: a configured address and checked parts", {
  # The email linked to the session's bookmark, whose address is the
  # browser's report of where the page is and whose inputs are whatever the
  # browser sent (R/email-link.R; reproduced in a browser on 2026-12-30: two
  # messages from the page and the link opened at another site).  The hostile
  # link below is such a bookmark; test-email-link.R has each case on its own.
  old <- .sprglobals$config
  on.exit(.sprglobals$config <- old, add = TRUE)
  .sprglobals$config <- DEFAULT_CONFIG
  part <- function(name, json) paste0(name, "=", utils::URLencode(json, reserved = TRUE))
  doses <- part("DT", '{"Drug":["propofol"],"Time":["0"],"Dose":["2"],"Units":["mg/kg"]}')
  hostile <- paste0(
    "http://elsewhere.example:7411/Jane%20Roe%20MRN%204471/?_inputs_&",
    paste(part("age", "50"), part("sex", '"female"'),
          part("anything", '"John Doe DOB 1950-01-01"'),       # no such control
          part("creatinine", '"Mary Major, room 12"'),         # text where a number goes
          part("referenceTime", '"Jane Roe MRN 4471"'),        # the one text box a link restores
          part("recipient", '"john.doe@example.com"'),
          sep = "&"),
    "&_values_&", doses, "&",
    part("bayes", '{"Drug":["John Doe MRN 12345"],"Time":[20],"Concentration":[3]}'), "&",
    part("note", '"John Doe"'))
  link <- emailLink(hostile, emailLinkBase(DEFAULT_CONFIG))
  expect_identical(link, paste0("https://stanpumpr.io/?_inputs_&", part("age", "50"), "&",
                                part("sex", '"female"'), "&_values_&", doses))
  expect_no_match(utils::URLdecode(link), "elsewhere|John|Jane|Mary|4471|anything|recipient|note|bayes")
  # a dose table the reader would blank leaves no case, and no address
  # configured leaves no link
  unknown <- sub("propofol", "John%20Doe", hostile, fixed = TRUE)
  expect_identical(emailLink(unknown, emailLinkBase(DEFAULT_CONFIG)), "https://stanpumpr.io/")
  expect_identical(emailLink(hostile, emailLinkBase(list(public_url = "javascript:alert(1)"))), "")
  # Send is where it is applied, and the body is never given the address
  expect_true("emailLink" %in% all.names(body(app_server)))
  expect_false("recipient" %in% names(formals(generateBodyText)))
  expect_false("recipient" %in% names(formals(generateEmail)))
})

test_that("Email Slide is bounded across sessions, per worker and per recipient", {
  old <- .emailSends$log
  on.exit(.emailSends$log <- old)
  .emailSends$log <- NULL
  t0 <- as.POSIXct("2026-11-02 12:00:00", tz = "UTC")
  for (i in seq_len(EMAIL_RECIPIENT_LIMIT_PER_HOUR)) {
    expect_null(emailRateProblem("A@example.org", t0))
    recordEmailSend("a@example.org ", t0)
  }
  # the same address, however written
  expect_match(emailRateProblem("a@EXAMPLE.org", t0), "That address")
  expect_null(emailRateProblem("b@example.org", t0))
  # an hour later it is forgotten
  expect_null(emailRateProblem("a@example.org", t0 + EMAIL_LIMIT_WINDOW_SECONDS + 1))
  .emailSends$log <- NULL
  for (i in seq_len(EMAIL_WORKER_LIMIT_PER_HOUR)) recordEmailSend(paste0(i, "@example.org"), t0)
  expect_match(emailRateProblem("new@example.org", t0), "this hour")
})

test_that("the page's own policy: CSP directives, referrer, and an inline script no value can close", {
  # app_ui() uses numericInput(updateOn = ), which needs shiny 1.10
  skip_if_not_installed("shiny", "1.10.0")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  tags <- htmltools::renderTags(app_ui()(list()))
  html <- paste(as.character(tags$head), as.character(tags$html))
  # the attribute is HTML-escaped: ' is &#39;
  html <- gsub("&#39;", "'", html, fixed = TRUE)
  expect_match(html, "form-action 'self'", fixed = TRUE)
  expect_match(html, "object-src 'none'", fixed = TRUE)
  expect_match(html, "base-uri 'self'", fixed = TRUE)
  expect_match(html, '<meta name="referrer" content="same-origin"', fixed = TRUE)
  # connect-src is 'self' and nothing else unless a deployment notice is
  # polled: DEFAULT_CONFIG names no address, so the policy the 2026-11-02
  # audit set must be exactly as it was.
  expect_match(html, "connect-src 'self';", fixed = TRUE)
  script <- regmatches(html, regexpr("var drug_defaults=.*?</script>", html, perl = TRUE))
  expect_length(script, 1)
  expect_false(grepl("<", sub("</script>$", "", script), fixed = TRUE))
})

# The browser applies connect-src BEFORE it looks at the response's CORS
# headers, so with 'self' alone the notice's fetch never leaves the page and
# the band never appeared: the CORS end was checked when this was written and
# this end was not (Devin's review of PR 1268).  The widening is one origin,
# the one the setting itself names, and only where a notice is polled.
test_that("the deployment notice's origin is allowed, and only that one", {
  skip_if_not_installed("shiny", "1.10.0")
  oldConfig <- .sprglobals$config
  on.exit(.sprglobals$config <- oldConfig)
  policy <- function(extra) {
    .sprglobals$config <- c(extra, DEFAULT_CONFIG[!names(DEFAULT_CONFIG) %in% names(extra)])
    tags <- htmltools::renderTags(app_ui()(list()))
    html <- gsub("&#39;", "'", paste(as.character(tags$head)), fixed = TRUE)
    regmatches(html, regexpr("connect-src [^;]*;", html))
  }
  expect_equal(policy(list()), "connect-src 'self';")
  expect_equal(
    policy(list(deploy_notice_url =
      "https://raw.githubusercontent.com/StevenLShafer/stanpumpR/master/inst/extdata/deploy.json")),
    "connect-src 'self' https://raw.githubusercontent.com;")
  # Only the origin reaches the policy, never the path, and a port is kept
  expect_equal(policy(list(deploy_notice_url = "https://host.example:8443/a/b.json")),
               "connect-src 'self' https://host.example:8443;")
  # A setting deployNoticeUrl() refuses widens nothing
  for (bad in c("javascript:alert(1)", "http://host/f.json", "not a url", ""))
    expect_equal(policy(list(deploy_notice_url = bad)), "connect-src 'self';", info = bad)
})

# A tripwire, not a defence: the help pages and the API guide are repository
# Markdown rendered with its raw HTML allowed (shiny::markdown()), so a
# merged change could carry script.  What they render to may hold none.
test_that("the rendered help and API guide carry no script, handler or foreign embed", {
  root <- system.file(package = "stanpumpR")
  files <- c(list.files(file.path(root, "app-help"), "\\.md$", recursive = TRUE, full.names = TRUE),
             list.files(file.path(root, "apidocs"), "\\.md$", recursive = TRUE, full.names = TRUE))
  expect_gt(length(files), 100)
  bad <- "<script|<iframe|<object|<embed|<form|<base[ >]|<meta[ >]|<link[ >]|javascript:|\\son[a-z]+\\s*=|src=\"(https?:)?//"
  for (f in files) {
    html <- as.character(shiny::markdown(readLines(f, warn = FALSE, encoding = "UTF-8")))
    hit <- regmatches(html, regexpr(bad, html, ignore.case = TRUE, perl = TRUE))
    expect_length(hit, 0)
    if (length(hit)) message(basename(f), ": ", hit)
  }
})

test_that("a drug table value of </script> cannot close the inline script", {
  skip_if_not_installed("shiny", "1.10.0")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  hostile <- dd
  hostile$Category[1] <- "</script><b id=x>"
  local_mocked_bindings(getDrugDefaultsGlobal = function(...) hostile)
  tags <- htmltools::renderTags(app_ui()(list()))
  html <- paste(as.character(tags$head), as.character(tags$html))
  script <- regmatches(html, regexpr("var drug_defaults=.*?</script>", html, perl = TRUE))
  # jsonlite already writes "/" as "\\/"; "<" is now "\\u003c" as well
  expect_match(script, "\\u003c\\/script>\\u003cb id=x>", fixed = TRUE)
  expect_false(grepl("<b id=x>", html, fixed = TRUE))
})

# Devin's round-6 audit, L-5: a link carried the Visualizer's last click
test_that("the Visualizer's buttons are not saved in a link", {
  expect_true(all(c("openViewer", "openViewerDrug", "viewerBlocked") %in% bookmarksToExclude))
})

test_that("TDMEngineR's drug link: a hostile address opens no drug, shows nothing of itself, and ends no session", {
  # docs/security-hardening.md, 2.10.  "?drug=<name>" is read from what the
  # browser reports of the page's address, which is whatever a link held
  own <- as.character(tdmEngineShell(tdmEngineEdition()))
  hostile <- list(
    "?drug=%3Cscript%3Ealert(document.cookie)%3C/script%3E",
    "?drug=%22%3E%3Csvg%20onload%3Dalert(1)%3E",
    "?drug=..%2F..%2Fetc%2Fpasswd",
    "?drug=warfarin%0d%0aSet-Cookie:%20a%3Db",
    "?drug=Urgent:%20your%20session%20expired.%20Sign%20in%20at%20example.test",
    "?drug=warfarin&drug=tacrolimus",
    "?drug=warfarin=tacrolimus",
    "?drug=warfarin=",
    "?%64rug=warfarin%00",
    "?drug[]=warfarin",
    "?drug=%00warfarin",
    "?drug=%ff%fe%fd",
    "?drug=%E0%A4%A",
    paste0("?drug=", strrep("%41", 4000)),
    paste0("?", strrep("x=1&", 3000), "drug=warfarin"),
    c("?drug=warfarin", "?drug=tacrolimus"),
    list(drug = "warfarin"),
    NA_character_, 1e6, TRUE)
  for (search in hostile) {
    info <- substr(paste(format(search), collapse = " "), 1, 50)
    link <- expect_no_error(tdmEngineLink(search))
    # no drug is opened: neither the one a readable part names nor any other
    expect_null(link$drug, info = info)
    expect_null(link$edition, info = info)
    # (an address that names no drug gets no notice at all)
    html <- paste(as.character(link$notice), collapse = "")
    for (piece in c("<script", "<svg", "onload", "alert(", "passwd", "Set-Cookie", "Urgent",
                    "example.test", "AAAA", "x=1"))
      expect_false(grepl(piece, html, fixed = TRUE), info = paste(info, piece))
  }
  # the same through the server: the page is TDMEngineR's own, every time
  shown <- list()
  for (search in hostile[1:15]) {
    server <- tdmEngineAppServer
    formals(server)["search"] <- list(search)
    formals(server)$show <- function(session, edition, linked)
      shown[[length(shown) + 1]] <<- list(drug = edition$drug, linked = linked)
    expect_no_error(shiny::testServer(server, {
      expect_false(linked)
      expect_identical(as.character(tdmEngineShell(edition)), own)
    }))
  }
  expect_length(shown, 15)
  expect_true(all(vapply(shown, function(x) is.null(x$drug) && !x$linked, logical(1))))

  # A link chooses among the page's own drugs and nothing else: a model the
  # program chooses for the patient, a metabolite and a hidden drug are not
  # opened, whatever the address says
  for (name in c("etoposideDuong", "desethylamiodarone", "cocaine", "sevoflurane"))
    expect_null(tdmEngineLink(paste0("?drug=", name))$edition, info = name)
  # and a drug's page has no control that chooses the drug, so nothing a
  # browser sends afterwards changes it
  expect_false(grepl('id="tdmDrug"', as.character(tdmEngineShell(tdmEngineLink("?drug=warfarin")$edition)),
                     fixed = TRUE))
})

