# mailcheck: what is actually stopping the mail on this host
#
# A deployment of stanpumpR on Posit Connect Cloud could not count the
# month's Single Paper Review usage, and the inference drawn from that -- the
# mail ports are blocked -- reached Posit Support as a request to open 587.
# Autumn Infandino replied that 587 was never closed: Connect Cloud blocks
# only outbound 25.  So the cause is somewhere else, and nobody has seen the
# error, because stanpumpR reports "This month's reviews could not be counted
# just now" and swallows what curl said.
#
# This app exists to see it.  It carries none of stanpumpR: one file, base R
# plus shiny and curl, so it publishes in seconds rather than installing a
# package of several hundred drug models to test two sockets.
#
# IT REPORTS WHAT IT OBSERVED AND NAMES CANDIDATE CAUSES.  IT NEVER DECLARES
# ONE.  That rule is the whole design, and it is written in blood: the first
# draft of this file told the reader that a pair of failed sockets WAS a
# blocked port and that a failed login WAS a rejected password, which is the
# same unearned certainty that sent a wrong bug report to a vendor.  Devin
# and CodeRabbit both caught it here (PR 1332).  A diagnostic that guesses is
# worse than none, because its guess is quoted.
#
# WHAT IT CAN AND CANNOT SEPARATE.  A curl mail probe does DNS, TCP, TLS and
# AUTH in one call, so a bare failure does not say which stage failed.  Two
# things narrow it: the plain TCP probes below, which use base R sockets and
# so test reachability alone, and curl's own error text, which usually names
# the stage (curlStage()).  Where neither settles it, the row says
# "inconclusive" and prints the error verbatim.  That verbatim text is what
# Posit Support asked for.
#
# THE CONTROLS decide whether any other row can be trusted:
#   HTTPS      must succeed everywhere.  Connect Cloud downloads web fonts at
#              startup, so a failure here means egress in general, not mail.
#   port 25    expected to FAIL on Connect Cloud, which blocks it and nothing
#              else.  On a laptop it is normally OPEN; that is the contrast
#              the control exists for, not a fault.
#
# Credentials come from the content environment, as they do on Connect Cloud
# where there is no config.yml: MAILCHECK_USERNAME and MAILCHECK_PASSWORD,
# falling back to STANPUMPR_EMAIL_USERNAME and STANPUMPR_EMAIL_PASSWORD so
# the soak's own values can be used unchanged.  The password is never shown,
# never logged, and never leaves the R process; only its length and whether
# it contains a space are reported, a Gmail app password being displayed in
# four groups of four and often pasted with the spaces left in.

library(shiny)

MAILCHECK_TIMEOUT <- 15

# What stanpumpR's own counter asks for, so that the AUTH rung reproduces
# the call that fails rather than an easier one.  An INBOX probe would open
# a mailbox the counter never touches and could report OK while the count
# still failed on a mailbox Gmail will not select (Devin on PR 1332).
MAILCHECK_IMAP_URL <- "imaps://imap.gmail.com:993/"
MAILCHECK_MAILBOX <- "[Gmail]/Sent Mail"
MAILCHECK_SUBJECT <- "stanpumpR Single Paper Review: shared key used"

# --- reading an error ---------------------------------------------------

# Which stage a curl error names, where it names one.  This is evidence, not
# inference: if the text does not say, the answer is "unclassified" and the
# caller must not pretend otherwise.
curlStage <- function(message) {
  m <- tolower(message)
  if (grepl("could not resolve|name or service not known|resolving timed out", m)) return("DNS")
  if (grepl("connection refused|connection timed out|failed to connect|couldn't connect|network is unreachable", m)) return("TCP")
  if (grepl("ssl|tls|certificate|handshake", m)) return("TLS")
  if (grepl("auth|login|credential|password|5\\.7\\.|invalid user", m)) return("AUTH")
  "unclassified"
}

timed <- function(expr) {
  started <- Sys.time()
  out <- expr
  out$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
  out
}

# --- the probes ---------------------------------------------------------

# Reachability ALONE, by base R socket, so that a bare TCP failure cannot be
# confused with a protocol one.  `greet` only for a port that speaks
# plaintext first (25 and 587 do).  993 is implicit TLS and says nothing
# until the handshake, so reading a line there blocks until the socket times
# out: run on a laptop first, it reported "connected, no greeting" after
# 10.15 s, which on a host under suspicion would read exactly like a port
# being swallowed.  A probe whose slowest answer is its success cannot tell a
# block from a delay.
tcpProbe <- function(host, port, timeout = MAILCHECK_TIMEOUT, greet = TRUE) {
  timed(tryCatch({
    con <- socketConnection(host = host, port = port, open = "r+",
                            blocking = TRUE, timeout = timeout)
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    greeting <- if (greet) {
      tryCatch(readLines(con, n = 1, warn = FALSE), error = function(e) character(0))
    } else character(0)
    list(ok = TRUE, stage = "TCP",
         detail = if (length(greeting)) greeting[[1]]
                  else if (greet) "(connected, no greeting)"
                  else "(connected; implicit TLS, no plaintext greeting expected)")
  }, error = function(e) list(ok = FALSE, stage = "TCP", detail = conditionMessage(e)),
     warning = function(w) list(ok = FALSE, stage = "TCP", detail = conditionMessage(w))))
}

# TLS WITHOUT CREDENTIALS, so that a host can be asked whether it trusts
# Gmail's certificates even where no password is set (Devin on PR 1332): an
# open socket proves nothing about the handshake.  curl is told to connect
# and stop.
tlsProbe <- function(url, timeout = MAILCHECK_TIMEOUT) {
  timed(tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, use_ssl = 3L, connect_only = TRUE,
                        ssl_verifypeer = 1L, ssl_verifyhost = 2L,
                        connecttimeout = timeout, timeout = timeout)
    curl::curl_fetch_memory(url, handle = h)
    list(ok = TRUE, stage = "TLS", detail = "handshake completed, certificate verified")
  }, error = function(e) {
    msg <- conditionMessage(e)
    list(ok = FALSE, stage = curlStage(msg), detail = msg)
  }))
}

# The IMAP count stanpumpR makes, with nothing caught: the same URL, the same
# mailbox, the same SINCE and SUBJECT search, and the same check that a
# SEARCH response came back at all -- the counter rejects a reply without
# one, so a probe that skipped the check could pass where the count fails.
imapProbe <- function(username, password, mailbox, subject, timeout = MAILCHECK_TIMEOUT) {
  if (!nzchar(username) || !nzchar(password)) {
    return(list(ok = NA, stage = "AUTH", detail = "skipped: no credentials in the environment",
                seconds = NA_real_))
  }
  since <- format(as.Date(format(Sys.Date(), "%Y-%m-01")), "%d-%b-%Y")
  timed(tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, username = username, password = password, use_ssl = 3L,
                        customrequest = paste0("SEARCH SINCE ", since,
                                               " SUBJECT \"", gsub("\"", "", subject, fixed = TRUE), "\""),
                        connecttimeout = timeout, timeout = timeout)
    res <- curl::curl_fetch_memory(paste0(MAILCHECK_IMAP_URL,
                                          utils::URLencode(mailbox, reserved = TRUE)), handle = h)
    text <- rawToChar(res$content)
    line <- regmatches(text, regexpr("\\* SEARCH[ 0-9]*", text))
    if (!length(line)) {
      return(list(ok = FALSE, stage = "unclassified",
                  detail = paste0("connected and authenticated, but the mailbox gave no SEARCH ",
                                  "response -- which is the counter's own failure: ",
                                  substr(gsub("[\r\n]+", " ", text), 1, 200))))
    }
    n <- length(regmatches(line, gregexpr("[0-9]+", line))[[1]])
    list(ok = TRUE, stage = "AUTH",
         detail = paste0("counted ", n, " usage message(s) in ", mailbox, " since ", since))
  }, error = function(e) {
    msg <- conditionMessage(e)
    list(ok = FALSE, stage = curlStage(msg), detail = msg)
  }))
}

# SMTP as far as the login, without sending anything: a handle with no
# recipient authenticates and stops.
smtpProbe <- function(username, password, timeout = MAILCHECK_TIMEOUT) {
  if (!nzchar(username) || !nzchar(password)) {
    return(list(ok = NA, stage = "AUTH", detail = "skipped: no credentials in the environment",
                seconds = NA_real_))
  }
  timed(tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, username = username, password = password, use_ssl = 3L,
                        connecttimeout = timeout, timeout = timeout)
    res <- curl::curl_fetch_memory("smtp://smtp.gmail.com:587", handle = h)
    list(ok = TRUE, stage = "AUTH", detail = paste0("status ", res$status_code, "; authenticated"))
  }, error = function(e) {
    msg <- conditionMessage(e)
    list(ok = FALSE, stage = curlStage(msg), detail = msg)
  }))
}

httpsProbe <- function(timeout = MAILCHECK_TIMEOUT) {
  timed(tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, connecttimeout = timeout, timeout = timeout, nobody = TRUE)
    res <- curl::curl_fetch_memory("https://www.google.com/generate_204", handle = h)
    list(ok = TRUE, stage = "TCP", detail = paste("status", res$status_code))
  }, error = function(e) {
    msg <- conditionMessage(e)
    list(ok = FALSE, stage = curlStage(msg), detail = msg)
  }))
}

# --- credentials --------------------------------------------------------

envOr <- function(default, ...) {
  for (name in c(...)) {
    value <- Sys.getenv(name, unset = "")
    if (nzchar(value)) return(list(value = value, from = name))
  }
  list(value = default, from = "(default)")
}

credentials <- function() {
  list(username = envOr("", "MAILCHECK_USERNAME", "STANPUMPR_EMAIL_USERNAME"),
       password = envOr("", "MAILCHECK_PASSWORD", "STANPUMPR_EMAIL_PASSWORD"),
       mailbox  = envOr(MAILCHECK_MAILBOX, "MAILCHECK_MAILBOX",
                        "STANPUMPR_PAPER_REVIEW_USAGE_MAILBOX"),
       subject  = envOr(MAILCHECK_SUBJECT, "MAILCHECK_SUBJECT"))
}

# What can be said about a password without saying any of it.  A Gmail app
# password is shown as four groups of four and is often pasted with the
# spaces left in, which is a difference between a value typed into a content
# environment by hand and one written from a secret -- the one thing the
# original A/B never held constant.
passwordShape <- function(password) {
  if (!nzchar(password)) return("absent")
  paste0(nchar(password), " characters",
         if (grepl("[[:space:]]", password)) ", CONTAINS WHITESPACE" else ", no whitespace",
         if (grepl("^<", password)) ", looks like a placeholder" else "")
}

# Any viewer of the content could otherwise run this and see the account
# address and the mailbox counts (Devin on PR 1332).  Set MAILCHECK_KEY and
# the button asks for it; leave it unset only where the content is private.
accessKey <- function() Sys.getenv("MAILCHECK_KEY", unset = "")

runAll <- function() {
  cred <- credentials()
  user <- cred$username$value
  pass <- cred$password$value
  list(
    env = list(
      username = if (nzchar(user)) user else "(absent)",
      usernameFrom = cred$username$from,
      passwordFrom = cred$password$from,
      password = passwordShape(pass),
      mailbox = paste0(cred$mailbox$value, "  [", cred$mailbox$from, "]"),
      r = R.version.string,
      curl = as.character(utils::packageVersion("curl")),
      libcurl = curl::curl_version()$version,
      ssl = curl::curl_version()$ssl_version,
      host = Sys.info()[["nodename"]]
    ),
    rungs = list(
      "HTTPS (control: must succeed)"                = httpsProbe(),
      "TCP smtp.gmail.com:587"                       = tcpProbe("smtp.gmail.com", 587),
      "TCP imap.gmail.com:993"                       = tcpProbe("imap.gmail.com", 993, greet = FALSE),
      "TCP smtp.gmail.com:25 (control)"              = tcpProbe("smtp.gmail.com", 25),
      "TLS imaps://imap.gmail.com:993 (no login)"    = tlsProbe("imaps://imap.gmail.com:993/"),
      "TLS smtps://smtp.gmail.com:465 (no login)"    = tlsProbe("smtps://smtp.gmail.com:465"),
      "SMTP login on 587"                            = smtpProbe(user, pass),
      "IMAP count, as stanpumpR makes it"            = imapProbe(user, pass, cred$mailbox$value,
                                                                 cred$subject$value)
    )
  )
}

report <- function(result) {
  lines <- c("=== environment ===")
  for (name in names(result$env)) {
    lines <- c(lines, sprintf("%-14s %s", name, result$env[[name]]))
  }
  lines <- c(lines, "", "=== what was observed ===")
  for (name in names(result$rungs)) {
    r <- result$rungs[[name]]
    mark <- if (is.na(r$ok)) "SKIP" else if (isTRUE(r$ok)) "OK" else "FAIL"
    lines <- c(lines, sprintf("%-46s %-5s %-13s %6s  %s", name, mark,
                              if (isTRUE(r$ok) || is.na(r$ok)) "" else paste0("failed at ", r$stage),
                              if (is.null(r$seconds) || is.na(r$seconds)) "" else paste0(r$seconds, "s"),
                              r$detail))
  }

  https <- result$rungs[["HTTPS (control: must succeed)"]]
  p25 <- result$rungs[["TCP smtp.gmail.com:25 (control)"]]
  lines <- c(lines, "", "=== reading it ===")
  if (!isTRUE(https$ok)) {
    lines <- c(lines,
      "The HTTPS control FAILED, so nothing below it can be relied on: this",
      "host's outbound access is restricted in general, not for mail alone.")
  } else {
    lines <- c(lines, "The HTTPS control succeeded, so ordinary outbound access works here.")
  }
  lines <- c(lines, if (isTRUE(p25$ok)) {
      paste("Port 25 is OPEN here. On a laptop that is normal. On Posit Connect Cloud it",
            "would be unexpected, since Posit blocks 25 and nothing else -- there, an open",
            "25 would mean this harness is not measuring what it claims.")
    } else {
      # Not "closed": a refusal, a timeout and a name that does not resolve
      # all arrive here, and the probe cannot tell them apart (CodeRabbit on
      # PR 1332, in the one branch of this report I had not held to its own
      # rule).  Say what happened and let the stage and the error speak.
      paste0("The port 25 probe did not connect (", p25$stage, ": ", p25$detail,
             "). On Connect Cloud a failure here is expected, Posit blocking 25 and ",
             "nothing else. The probe cannot distinguish a refusal from a timeout or ",
             "a name that did not resolve, so this says the connection failed rather ",
             "than that the port is closed -- and if the mail rows failed in the same ",
             "way, read this row as evidence about the harness, not about port 25.")
    })

  lines <- c(lines, "",
    "Each failed row says the stage its error named, and prints the error",
    "verbatim. That text is what Posit Support asked for. Where the error",
    "does not name a stage the row says 'unclassified' -- the probes cannot",
    "tell which stage failed, and this report will not guess.",
    "",
    "Candidate causes, to be chosen between by the rows above and not by this",
    "list: a blocked port (TCP fails while HTTPS succeeds); a name that does",
    "not resolve (DNS); a certificate this host will not trust (TLS, and the",
    "credential-free TLS rows test exactly that); a password refused by the",
    "provider (AUTH, and only AUTH); a value damaged on its way into the",
    "content environment (see the password line, and whether it holds",
    "whitespace); or a mailbox the account cannot select, which is the",
    "counter's own failure and is reported as such rather than as a login",
    "problem.")
  paste(lines, collapse = "\n")
}

ui <- fluidPage(
  titlePanel("mailcheck"),
  p("What is actually stopping the mail on this host. Nothing is sent: the",
    "SMTP row stops at the login. The password is never shown."),
  if (nzchar(accessKey())) passwordInput("key", "Access key") else NULL,
  actionButton("run", "Run the probes", class = "btn-primary"),
  tags$pre(style = "white-space: pre-wrap; font-size: 12px; margin-top: 1em;",
           textOutput("out", container = tags$code))
)

server <- function(input, output, session) {
  result <- eventReactive(input$run, {
    if (nzchar(accessKey()) && !identical(input$key, accessKey())) {
      "This deployment is key-protected (MAILCHECK_KEY). Enter the key to run."
    } else {
      report(runAll())
    }
  }, ignoreNULL = TRUE)
  output$out <- renderText({
    if (input$run == 0) "Press the button." else result()
  })
}

shinyApp(ui, server)
